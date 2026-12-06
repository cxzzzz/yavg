#include "llvm/Analysis/LoopInfo.h"
#include "llvm/Analysis/PostDominators.h"
#include "llvm/IR/Attributes.h"
#include "llvm/IR/BasicBlock.h"
#include "llvm/IR/Constants.h"
#include "llvm/IR/Dominators.h"
#include "llvm/IR/Function.h"
#include "llvm/IR/IRBuilder.h"
#include "llvm/IR/InlineAsm.h"
#include "llvm/IR/Instructions.h"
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

    LLVMContext &Ctx = F.getContext();
    Type *I32Ty = Type::getInt32Ty(Ctx);
    Type *I1Ty = Type::getInt1Ty(Ctx);
    Type *VoidTy = Type::getVoidTy(Ctx);

    // 1. Classify all conditional branches into loop-exit vs. normal branches.
    std::vector<LoopExitSite> LoopExits;
    std::vector<BasicBlock *> NormalBranches;

    for (BasicBlock &BB : F) {
      auto *BI = dyn_cast<BranchInst>(BB.getTerminator());
      if (!BI || !BI->isConditional()) {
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

    // 3. Insert SPLIT before each normal conditional branch and record its IPDOM.
    std::map<BasicBlock *, std::vector<SplitSite>> JoinsByIPDOM;

    FunctionType *SplitFTy = FunctionType::get(I32Ty, {I1Ty}, false);
    InlineAsm *SplitAsm =
        InlineAsm::get(SplitFTy, ".insn r 0x0b, 0, 0, $0, $1, x0", "=r,r", true);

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

    // 5. Insert PRED before each loop-exit conditional branch (AFTER any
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

    // 6. Verify generated IR integrity before returning.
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
