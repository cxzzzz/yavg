#include "llvm/Analysis/CycleAnalysis.h"
#include "llvm/Analysis/LoopInfo.h"
#include "llvm/Analysis/PostDominators.h"
#include "llvm/Analysis/TargetTransformInfo.h"
#include "llvm/Analysis/TargetTransformInfoImpl.h"
#include "llvm/Analysis/UniformityAnalysis.h"
#include "llvm/ADT/GenericUniformityImpl.h"
#include "llvm/IR/Attributes.h"
#include "llvm/IR/BasicBlock.h"
#include "llvm/IR/Constants.h"
#include "llvm/IR/Dominators.h"
#include "llvm/IR/Function.h"
#include "llvm/IR/GlobalVariable.h"
#include "llvm/IR/IRBuilder.h"
#include "llvm/IR/InlineAsm.h"
#include "llvm/IR/Instructions.h"
#include "llvm/IR/Intrinsics.h"
#include "llvm/IR/PassManager.h"
#include "llvm/IR/Verifier.h"
#include "llvm/Passes/PassBuilder.h"
#include "llvm/Passes/PassPlugin.h"
#include "llvm/Support/ErrorHandling.h"
#include "llvm/Support/raw_ostream.h"
#include "llvm/Transforms/Utils/LoopUtils.h"
#include "llvm/Transforms/Utils/SSAUpdater.h"

#include <algorithm>
#include <map>
#include <vector>

using namespace llvm;

namespace {

/// Minimal TargetTransformInfo implementation describing YAVG SIMT divergence
/// sources so we can directly reuse LLVM's battle-tested UniformityInfo.
class YavgTTIImpl : public TargetTransformInfoImplCRTPBase<YavgTTIImpl> {
public:
  explicit YavgTTIImpl(const DataLayout &DL)
      : TargetTransformInfoImplCRTPBase<YavgTTIImpl>(DL) {}

  bool hasBranchDivergence(const Function *F = nullptr) const { return true; }

  bool isSourceOfDivergence(const Value *V) const {
    // 1. Thread-private stack slots (any alloca surviving mem2reg).
    if (isa<AllocaInst>(V)) {
      return true;
    }

    // 2. Thread-local globals (e.g. __local__ threadIdx).
    if (auto *GV = dyn_cast<GlobalVariable>(V)) {
      return GV->isThreadLocal();
    }

    // 3. Conservative: non-entry function arguments may vary per thread.
    //    main() and __global__ kernels (.text.kernel) receive warp-uniform args.
    if (auto *Arg = dyn_cast<Argument>(V)) {
      const Function *F = Arg->getParent();
      return F->getName() != "main" && F->getSection() != ".text.kernel";
    }

    // 4. Volatile loads (e.g. MMIO polling) may return different values per lane.
    if (auto *LI = dyn_cast<LoadInst>(V)) {
      return LI->isVolatile();
    }

    // 5. Calls & inline asm.
    if (auto *CB = dyn_cast<CallBase>(V)) {
      if (auto *IA = dyn_cast<InlineAsm>(CB->getCalledOperand())) {
        StringRef Asm = IA->getAsmString();
        // Warp-uniform CSRs (warpId=0xCC1, tmask=0xCC4), fences, and barriers.
        if (Asm.contains_insensitive("0xCC1") ||
            Asm.contains_insensitive("0xCC4") ||
            Asm.contains_insensitive("fence") ||
            Asm.contains(".insn r 0x0b, 3,")) {
          return false;
        }
        // Thread-ID CSRs (0xCC0, 0xF14) and any other unknown inline asm.
        return true;
      }

      if (auto *Callee = CB->getCalledFunction()) {
        if (Callee->getIntrinsicID() == Intrinsic::threadlocal_address) {
          return true;
        }
        // Pure LLVM intrinsics (e.g. llvm.abs/smin/smax) only depend on operands.
        if (Callee->isIntrinsic() && Callee->doesNotAccessMemory()) {
          return false;
        }
      }
      // Conservative for arbitrary function calls.
      return true;
    }

    return false;
  }
};

struct SplitSite {
  BasicBlock *BranchBB;
  BasicBlock *IPDOM;
  Value *SplitResult;
  unsigned DomDepth;
};

struct LoopExitSite {
  BasicBlock *BranchBB;
  Loop *L;
  bool StayOnTrue;
};

class LowerSimtControlFlowPass : public PassInfoMixin<LowerSimtControlFlowPass> {
public:
  static bool isRequired() { return true; }

  PreservedAnalyses run(Function &F, FunctionAnalysisManager &FAM) {
    if (F.isDeclaration()) {
      return PreservedAnalyses::all();
    }

    auto &DT = FAM.getResult<DominatorTreeAnalysis>(F);
    auto &PDT = FAM.getResult<PostDominatorTreeAnalysis>(F);
    auto &LI = FAM.getResult<LoopAnalysis>(F);
    auto &CI = FAM.getResult<CycleAnalysis>(F);

    // Run LLVM's official UniformityInfo using YAVG's divergence source rules.
    TargetTransformInfo YavgTTI(YavgTTIImpl(F.getDataLayout()));
    UniformityInfo UI(DT, CI, &YavgTTI);
    UI.compute();

    LLVMContext &Ctx = F.getContext();
    Type *I32Ty = Type::getInt32Ty(Ctx);
    Type *I1Ty = Type::getInt1Ty(Ctx);
    Type *VoidTy = Type::getVoidTy(Ctx);

    // 1. Classify divergent conditional branches into loop-exit vs. normal branches,
    //    skipping provably uniform branches.
    std::vector<LoopExitSite> LoopExits;
    std::vector<BasicBlock *> NormalBranches;

    for (BasicBlock &BB : F) {
      auto *BI = dyn_cast<BranchInst>(BB.getTerminator());
      if (!BI || !BI->isConditional()) {
        continue;
      }

      if (UI.isUniform(BI)) {
        continue;
      }

      Loop *L = LI.getLoopFor(&BB);
      BasicBlock *S0 = BI->getSuccessor(0);
      BasicBlock *S1 = BI->getSuccessor(1);

      if (L) {
        bool In0 = L->contains(S0);
        bool In1 = L->contains(S1);
        if (In0 != In1) {
          LoopExits.push_back({&BB, L, In0});
          continue;
        }
      }
      NormalBranches.push_back(&BB);
    }

    if (LoopExits.empty() && NormalBranches.empty()) {
      return PreservedAnalyses::all();
    }

    // 2. Ensure every loop that needs PRED has a dedicated preheader BEFORE
    //    inserting any SPLIT/JOIN or reading DT depths.
    std::map<Loop *, Value *> LoopSavedMasks;
    bool CfgModified = false;

    for (const LoopExitSite &Site : LoopExits) {
      if (LoopSavedMasks.count(Site.L)) {
        continue;
      }
      BasicBlock *Preheader = Site.L->getLoopPreheader();
      if (!Preheader) {
        Preheader = InsertPreheaderForLoop(Site.L, &DT, &LI, nullptr, false);
        CfgModified = true;
      }
      if (!Preheader) {
        errs() << "LowerSimtControlFlow error: loop in function '" << F.getName()
               << "' (header '" << Site.L->getHeader()->getName()
               << "') has no preheader after loop-simplify/structurizecfg.\n";
        report_fatal_error("Missing loop preheader in LowerSimtControlFlowPass");
      }

      IRBuilder<> PreBuilder(Preheader->getTerminator());
      FunctionType *CsrFTy = FunctionType::get(I32Ty, false);
      InlineAsm *CsrAsm = InlineAsm::get(CsrFTy, "csrr $0, 0xCC4", "=r", true);
      CallInst *SavedMask = PreBuilder.CreateCall(CsrAsm);
      SavedMask->addFnAttr(Attribute::Convergent);
      LoopSavedMasks[Site.L] = SavedMask;
    }

    if (CfgModified) {
      DT.recalculate(F);
      PDT.recalculate(F);
    }

    // 3. Insert SPLIT before each divergent normal conditional branch and record its IPDOM.
    std::map<BasicBlock *, std::vector<SplitSite>> JoinsByIPDOM;

    FunctionType *SplitFTy = FunctionType::get(I32Ty, {I1Ty}, false);
    InlineAsm *SplitAsm =
        InlineAsm::get(SplitFTy, ".insn r 0x0b, 0, 0, $0, $1, x0", "=&r,r", true);

    for (BasicBlock *BB : NormalBranches) {
      auto *BI = cast<BranchInst>(BB->getTerminator());
      DomTreeNode *PostNode = PDT.getNode(BB);
      BasicBlock *IPDOM =
          (PostNode && PostNode->getIDom()) ? PostNode->getIDom()->getBlock() : nullptr;

      if (!IPDOM) {
        errs() << "LowerSimtControlFlow error: no IPDOM found for branch in function '"
               << F.getName() << "', block '" << BB->getName() << "' (succ0='"
               << BI->getSuccessor(0)->getName() << "', succ1='"
               << BI->getSuccessor(1)->getName() << "').\n";
        report_fatal_error("Missing IPDOM for conditional branch in LowerSimtControlFlowPass");
      }

      IRBuilder<> SplitBuilder(BI);
      CallInst *SplitRes = SplitBuilder.CreateCall(SplitAsm, {BI->getCondition()});
      SplitRes->addFnAttr(Attribute::Convergent);

      DomTreeNode *DomNode = DT.getNode(BB);
      unsigned DomDepth = DomNode ? DomNode->getLevel() : 0;
      JoinsByIPDOM[IPDOM].push_back({BB, IPDOM, SplitRes, DomDepth});
    }

    // 4. Insert JOINs at each IPDOM block in descending DominatorTree depth order
    //    (innermost branch joins first to preserve LIFO IPDOM stack nesting).
    FunctionType *JoinFTy = FunctionType::get(VoidTy, {I32Ty}, false);
    InlineAsm *JoinAsm =
        InlineAsm::get(JoinFTy, ".insn r 0x0b, 1, 0, x0, $0, x0", "r", true);

    for (auto &[IPDOM, Sites] : JoinsByIPDOM) {
      std::stable_sort(Sites.begin(), Sites.end(),
                       [](const SplitSite &A, const SplitSite &B) {
                         return A.DomDepth > B.DomDepth;
                       });

      // Compute SSA values at IPDOM first (SSAUpdater may add PHI nodes at top of IPDOM).
      std::vector<Value *> JoinArgs;
      JoinArgs.reserve(Sites.size());
      for (const SplitSite &Site : Sites) {
        JoinArgs.push_back(getJoinArgAtIPDOM(Site.BranchBB, IPDOM, Site.SplitResult, DT, F, I32Ty));
      }

      // Insert JOIN calls right after all PHIs in IPDOM.
      IRBuilder<> JoinBuilder(&*IPDOM->getFirstInsertionPt());
      for (Value *Arg : JoinArgs) {
        CallInst *JoinCall = JoinBuilder.CreateCall(JoinAsm, {Arg});
        JoinCall->addFnAttr(Attribute::Convergent);
      }
    }

    // 5. Insert PRED before each divergent loop-exit conditional branch (AFTER any
    //    JOINs that also landed in the latch/Flow block).
    FunctionType *PredFTy = FunctionType::get(VoidTy, {I1Ty, I32Ty}, false);
    InlineAsm *PredAsm =
        InlineAsm::get(PredFTy, ".insn r 0x0b, 2, 0, x0, $0, $1", "r,r", true);
    InlineAsm *PredNegAsm =
        InlineAsm::get(PredFTy, ".insn r 0x0b, 2, 1, x0, $0, $1", "r,r", true);

    for (const LoopExitSite &Site : LoopExits) {
      auto *BI = cast<BranchInst>(Site.BranchBB->getTerminator());
      Value *SavedMask = LoopSavedMasks.at(Site.L);

      IRBuilder<> PredBuilder(BI);
      InlineAsm *Asm = Site.StayOnTrue ? PredAsm : PredNegAsm;
      CallInst *PredCall = PredBuilder.CreateCall(Asm, {BI->getCondition(), SavedMask});
      PredCall->addFnAttr(Attribute::Convergent);
    }

    // 6. Refine undef/poison PHI incoming values (introduced by StructurizeCFG
    //    on Flow blocks) to deterministic zero so llc -O0 never loads
    //    uninitialized stack memory (which differs between RTL and Emulator).
    for (BasicBlock &BB : F) {
      for (PHINode &PN : BB.phis()) {
        for (unsigned Idx = 0, E = PN.getNumIncomingValues(); Idx < E; ++Idx) {
          Value *Inc = PN.getIncomingValue(Idx);
          if (isa<UndefValue>(Inc)) {
            PN.setIncomingValue(Idx, Constant::getNullValue(PN.getType()));
          }
        }
      }
    }

    // 7. Verify generated IR integrity before returning.
    if (verifyFunction(F, &errs())) {
      report_fatal_error("LowerSimtControlFlowPass produced invalid IR");
    }

    return PreservedAnalyses::none();
  }

private:
  static Value *getJoinArgAtIPDOM(BasicBlock *BranchBB, BasicBlock *IPDOM,
                                  Value *SplitRes, DominatorTree &DT,
                                  Function &F, Type *I32Ty) {
    if (DT.dominates(BranchBB, IPDOM)) {
      return SplitRes;
    }

    BasicBlock *CommonDom = DT.findNearestCommonDominator(BranchBB, IPDOM);
    if (!CommonDom || CommonDom == IPDOM) {
      CommonDom = &F.getEntryBlock();
    }

    SSAUpdater Updater;
    Updater.Initialize(I32Ty, "yavg.dvg");
    Updater.AddAvailableValue(CommonDom, ConstantInt::get(I32Ty, 0));
    Updater.AddAvailableValue(BranchBB, SplitRes);
    return Updater.GetValueInMiddleOfBlock(IPDOM);
  }
};

} // namespace

extern "C" LLVM_ATTRIBUTE_WEAK PassPluginLibraryInfo llvmGetPassPluginInfo() {
  return {
      LLVM_PLUGIN_API_VERSION,
      "YavgLowerSimtControlFlow",
      LLVM_VERSION_STRING,
      [](PassBuilder &PB) {
        PB.registerPipelineParsingCallback(
            [](StringRef Name, FunctionPassManager &FPM,
               ArrayRef<PassBuilder::PipelineElement>) {
              if (Name == "yavg-lower-simt-cf") {
                FPM.addPass(LowerSimtControlFlowPass());
                return true;
              }
              return false;
            });
      }};
}
