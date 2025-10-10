package yavg.isa

import spinal.core.{AreaRoot, LiteralBuilder, log2Up}
import yavg.GlobalParam
import yavg.emu.{DCacheEmu, ICacheEmu, MemEmu}
import yavg.rtl.lib.MultiRange
import yavg.emu.core.{RegFileEmu, ScheduleEmu, SimtStackEmu}
import yavg.sim.{BasicSimContext, SimContext}
import yavg.lib.BigIntUtil._

import scala.util.control.Breaks.{break, breakable}
import scribe._

//trait VortexSimContext extends BasicSimContext {
//
//
//  val gp: GlobalParam
//  val regfile: RegFileEmu
//  val ipdomStack: SimtStackEmu[IPDOMItem]
//}

class VortexSimContext(val gp:GlobalParam) extends BasicSimContext {
  case class IPDOMItem(nextPC:Long, nextThreadMask:Seq[Boolean], isLast: Boolean)

  val regfile = new RegFileEmu(gp.warpNum, gp.threadNumPerWarp, gp.gpRegisterNum, 32)
  val schedule = new ScheduleEmu(gp)
  val iCache = new ICacheEmu(32)
  val dCache = new DCacheEmu()
  val ipdomStack = new SimtStackEmu[IPDOMItem](gp)

  def reset() = {
    schedule.activeWarps.foreach(_.update(false))
    schedule.activeWarps(0).update(true)

    schedule.activeThreads.foreach(_.foreach(_.update(false)))
    schedule.activeThreads(0)(0).update(true)

    for(i <- 0 until gp.warpNum; j <- 0 until gp.threadNumPerWarp; k <- 0 until gp.gpRegisterNum){
      regfile.write(i)(j)(k, 0)
    }

    iCache.reset()
    dCache.reset()
  }
}

object Vortex extends AreaRoot{
  val RS1 = RegSrcOperand(dataWidth = 32, addrWidth = 5)
  val RS2 = RegSrcOperand(dataWidth = 32, addrWidth = 5)
  val IMM_I = ImmOperand(dataWidth = 12)
  val IMM_L = ImmOperand(dataWidth = 20)
  val RD = RegDstOperand(dataWidth = 32, addrWidth = 5)

  protected abstract class VortexInstr extends Instruction {

  }

  trait WarpCtrlInstr


  abstract class RType extends VortexInstr with ThreadIndependentInstructionModel[VortexSimContext] {
    val RS1 = registerOperand(Vortex.RS1, MultiRange(15 to 19))
    val RS2 = registerOperand(Vortex.RS2,  MultiRange(20 to 24))
    val RD = registerOperand(Vortex.RD, MultiRange(7 to 11))

    def simOp(rs1: BigInt, rs2: BigInt): BigInt
    override def threadSim(warpId:Int, threadId: Int)(implicit ctx: VortexSimContext): Unit = {
      val rs1Value = ctx.regfile.read(warpId)(threadId)(RS1.addr)
      val rs2Value = ctx.regfile.read(warpId)(threadId)(RS2.addr)
      val rdValue = unsigned(simOp(rs1Value, rs2Value), width=32)
      ctx.regfile.write(warpId)(threadId)(RD.addr, rdValue)
    }
  }

  abstract class IType extends VortexInstr with ThreadIndependentInstructionModel[VortexSimContext] {
    val RS1 = registerOperand(Vortex.RS1,  MultiRange(15 to 19))
    val RD = registerOperand(Vortex.RD, MultiRange(7 to 11))
    val IMM = registerOperand(Vortex.IMM_I, MultiRange(20 to 31))

    def simOp(rs1: BigInt, imm: BigInt): BigInt
    override def threadSim(warpId:Int, threadId: Int)(implicit ctx: VortexSimContext): Unit = {
      val rs1Value = ctx.regfile.read(warpId)(threadId)(RS1.addr)
      val rdValue = unsigned(simOp(rs1Value, IMM.value), width=32)
      ctx.regfile.write(warpId)(threadId)(RD.addr, rdValue)
    }
  }

  case class ADD() extends RType {
    val uop = SingleDecoding(M"0000000----------000-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = rs1 + rs2
  }
  case class SUB() extends RType {
    val uop = SingleDecoding(M"0100000----------000-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = rs1 - rs2
  }
  case class SLL() extends RType {
    val uop = SingleDecoding(M"0000000----------001-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = rs1 << (rs2.toInt & 0x1f)
  }
  case class SRL() extends RType {
    val uop = SingleDecoding(M"0000000----------101-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = rs1 >> (rs2.toInt & 0x1f)
  }
  case class SRA() extends RType {
    val uop = SingleDecoding(M"0100000----------101-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = signed(rs1) >> (rs2.toInt & 0x1f)
  }
  case class SLT() extends RType {
    val uop = SingleDecoding(M"0000000----------010-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = { if(signed(rs1) < signed(rs2)) 1 else 0 }
  }
  case class SLTU() extends RType {
    val uop = SingleDecoding(M"0000000----------011-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = { if(rs1 < rs2) 1 else 0 }
  }
  case class XOR() extends RType {
    val uop = SingleDecoding(M"0000000----------100-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = rs1 ^ rs2
  }
  case class OR() extends RType {
    val uop = SingleDecoding(M"0000000----------110-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = rs1 | rs2
  }
  case class AND() extends RType {
    val uop = SingleDecoding(M"0000000----------111-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = rs1 & rs2
  }

  case class MUL() extends RType {
    val uop = SingleDecoding(M"0000001----------000-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = (rs1 * rs2) & 0xffffffffL
  }

  case class MULH() extends RType {
    val uop = SingleDecoding(M"0000001----------001-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = (unsigned(signed(rs1, width=32) * signed(rs2, width=32), width=64) >> 32) & 0xffffffffL
  }

  case class MULHSU() extends RType {
    val uop = SingleDecoding(M"0000001----------010-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = (unsigned(signed(rs1, width=32) * rs2, width=64) >> 32) & 0xffffffffL
  }

  case class MULHU() extends RType {
    val uop = SingleDecoding(M"0000001----------011-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = ((unsigned(rs1, width=32) * unsigned(rs2, width=32)) >> 32) & 0xffffffffL
  }


  case class ADDI() extends IType {
    val uop = SingleDecoding(M"-----------------000-----0010011")
    override def simOp(rs1: BigInt, imm: BigInt): BigInt = rs1 + signed(imm, width=12)
  }

  case class SLTI() extends IType {
    val uop = SingleDecoding(M"-----------------010-----0010011")
    override def simOp(rs1: BigInt, imm: BigInt): BigInt = { if(signed(rs1) < signed(imm, width=12)) 1 else 0 }
  }

  case class SLTIU() extends IType {
    val uop = SingleDecoding(M"-----------------011-----0010011")
    override def simOp(rs1: BigInt, imm: BigInt): BigInt = { if(rs1 < unsigned(signed(imm, width=12), width=32)) 1 else 0 }
  }

  case class XORI() extends IType {
    val uop = SingleDecoding(M"-----------------100-----0010011")
    override def simOp(rs1: BigInt, imm: BigInt): BigInt = rs1 ^ unsigned(signed(imm, width=12), width=32)
  }

  case class ORI() extends IType {
    val uop = SingleDecoding(M"-----------------110-----0010011")
    override def simOp(rs1: BigInt, imm: BigInt): BigInt = rs1 | unsigned(signed(imm, width=12), width=32)
  }

  case class ANDI() extends IType {
    val uop = SingleDecoding(M"-----------------111-----0010011")
    override def simOp(rs1: BigInt, imm: BigInt): BigInt = rs1 & unsigned(signed(imm, width=12), width=32)
  }

  val IMM_SHIFTI = ImmOperand(5)
  abstract class ShiftIType extends VortexInstr with ThreadIndependentInstructionModel[VortexSimContext] {
    val RS1 = registerOperand(Vortex.RS1,  MultiRange(15 to 19))
    val RD = registerOperand(Vortex.RD, MultiRange(7 to 11))
    val IMM = registerOperand(IMM_SHIFTI, MultiRange(20 to 24))

    def simOp(rs1: BigInt, imm: BigInt): BigInt
    override def threadSim(warpId:Int, threadId: Int)(implicit ctx: VortexSimContext): Unit = {
      val rs1Value = ctx.regfile.read(warpId)(threadId)(RS1.addr)
      val rdValue = unsigned(simOp(rs1Value, IMM.value), width=32)
      ctx.regfile.write(warpId)(threadId)(RD.addr, rdValue)
    }
  }

  case class SLLI() extends ShiftIType {
    val uop = SingleDecoding(M"0000000----------001-----0010011")
    override def simOp(rs1: BigInt, imm: BigInt): BigInt = rs1 << ((imm & 0x1F).toInt)

  }

  case class SRLI() extends ShiftIType {
    val uop = SingleDecoding(M"0000000----------101-----0010011")
    override def simOp(rs1: BigInt, imm: BigInt): BigInt = rs1 >> ((imm & 0x1F).toInt)
  }

  case class SRAI() extends ShiftIType {
    val uop = SingleDecoding(M"0100000----------101-----0010011")
    override def simOp(rs1: BigInt, imm: BigInt): BigInt = signed(rs1) >> ((imm & 0x1F).toInt)
  }

  case class JAL() extends VortexInstr with WarpIndependentInstructionModel[VortexSimContext] {
    val uop = SingleDecoding(M"-------------------------1101111")
    val RD = registerOperand(Vortex.RD, MultiRange(7 to 11))
    val IMM = registerOperand(IMM_L, MultiRange(21 to 30, 20 to 20, 12 to 19, 31 to 31))
    override def warpSim(warpId: Int)(implicit ctx: VortexSimContext): Unit = {
      val pc = ctx.schedule.warpPCs(warpId).get
      val newPC = pc + signed(IMM.value, width=20) * 2
      assert(newPC % ctx.gp.instrByte == 0)
      val threadMasks = ctx.schedule.activeThreads(warpId).map(_.get)
      for (threadId <- 0 until threadMasks.length) {
        if(threadMasks(threadId)) ctx.regfile.write(warpId)(threadId)(RD.addr, pc + 4)
      }
      ctx.schedule.warpPCs(warpId).update(newPC.toLong)
    }
  }

  case class JALR() extends VortexInstr with WarpIndependentInstructionModel[VortexSimContext] {
    val uop = SingleDecoding(M"-----------------000-----1100111")
    val RS1 = registerOperand(Vortex.RS1,  MultiRange(15 to 19))
    val RD = registerOperand(Vortex.RD, MultiRange(7 to 11))
    val IMM = registerOperand(IMM_I, MultiRange(20 to 31))
    override def warpSim(warpId: Int)(implicit ctx: VortexSimContext): Unit = {
      val pc = ctx.schedule.warpPCs(warpId).get
      val threadMasks = ctx.schedule.activeThreads(warpId).map(_.get)
      val lastActiveThreadIndex = getLastActiveThreadIndex(threadMasks)
      val newPC = ctx.regfile.read(warpId)(lastActiveThreadIndex)(RS1.addr) + signed(IMM.value, width=12)
      assert(newPC % ctx.gp.instrByte == 0, f"jalr target address ${newPC} must be aligned to instruction byte")
      for (threadId <- 0 until threadMasks.length) {
        if(threadMasks(threadId)) ctx.regfile.write(warpId)(threadId)(RD.addr, pc + 4)
      }
      ctx.schedule.warpPCs(warpId).update(newPC.toLong)
    }
  }

  //case class CSRRW() extends IType with ThreadIndependentInstructionModel[VortexSimContext] {
  //  val uop = SingleDecoding(M"-----------------001-----1110011")
  //  override def simOp(rs1: BigInt, imm: BigInt): BigInt = ???
  //  override def threadSim(warpId:Int, threadId: Int)(implicit ctx: VortexSimContext): Unit = {
  //    throw new NotImplementedError("CSRRW is not implemented")
  //  }
  //}

  case class CSRRS() extends IType with ThreadIndependentInstructionModel[VortexSimContext] {
    val uop = SingleDecoding(M"-----------------010-----1110011")
    override def simOp(rs1: BigInt, imm: BigInt): BigInt = ???
    override def threadSim(warpId:Int, threadId: Int)(implicit ctx: VortexSimContext): Unit = {
      assert(RS1.addr == 0, "csrrs only support rs=0")
      var rdValue = 0
      IMM.value.toInt match {
        case 0xCC0 => rdValue =  threadId
        case 0xCC1 => rdValue =  warpId
        case 0xF14 => rdValue =  warpId * ctx.gp.threadNumPerWarp + threadId
      }
      ctx.regfile.write(warpId)(threadId)(RD.addr, rdValue)
    }
  }

  case class CSRRC() extends IType with ThreadIndependentInstructionModel[VortexSimContext] {
    val uop = SingleDecoding(M"-----------------011-----1110011")
    override def simOp(rs1: BigInt, imm: BigInt): BigInt = ???
    override def threadSim(warpId:Int, threadId: Int)(implicit ctx: VortexSimContext): Unit = {
      assert(RS1.addr == 0, "csrrs only support rs=0")
      var rdValue = 0
      IMM.value.toInt match {
        case 0xCC0 => rdValue =  threadId
        case 0xCC1 => rdValue =  warpId
        case 0xF14 => rdValue =  warpId * ctx.gp.threadNumPerWarp + threadId
      }
      ctx.regfile.write(warpId)(threadId)(RD.addr, rdValue)
    }
  }

  abstract class BType extends VortexInstr with WarpIndependentInstructionModel[VortexSimContext] {
    val RS1 = registerOperand(Vortex.RS1, MultiRange(15 to 19))
    val RS2 = registerOperand(Vortex.RS2, MultiRange(20 to 24))
    val IMM = registerOperand(IMM_I, MultiRange(8 to 11, 25 to 30, 7 to 7, 31 to 31))
    def branchOp(rs1:BigInt, rs2:BigInt) : Boolean
    override def warpSim(warpId: Int)(implicit ctx: VortexSimContext): Unit = {
      val pc = ctx.schedule.warpPCs(warpId).get
      val offset = signed(IMM.value, width=12) * 2
      val newPC = pc + offset
      assert(newPC % 4 == 0, "branch offset must be aligned to 4")
      val threadMasks = ctx.schedule.activeThreads(warpId).map(_.get)
      val enables = (0 until ctx.gp.threadNumPerWarp).collect{
        case i if threadMasks(i) => {
          val rs1Value = ctx.regfile.read(warpId)(i)(RS1.addr)
          val rs2Value = ctx.regfile.read(warpId)(i)(RS2.addr)
          branchOp(rs1Value, rs2Value)
        }
      }
      assert(enables.forall(_ == enables.head))
      if(enables.head) {
        ctx.schedule.warpPCs(warpId).update(newPC.toLong)
      }
    }
  }

  case class BEQ() extends BType {
    val uop = SingleDecoding(M"-----------------000-----1100011")
    override def branchOp(rs1: BigInt, rs2: BigInt): Boolean = rs1 == rs2
  }

  case class BNE() extends BType {
    val uop = SingleDecoding(M"-----------------001-----1100011")
    override def branchOp(rs1: BigInt, rs2: BigInt): Boolean = rs1 != rs2
  }

  case class BLT() extends BType {
    val uop = SingleDecoding(M"-----------------100-----1100011")
    override def branchOp(rs1: BigInt, rs2: BigInt): Boolean = signed(rs1) < signed(rs2)
  }
  case class BLTU() extends BType {
    val uop = SingleDecoding(M"-----------------110-----1100011")
    override def branchOp(rs1: BigInt, rs2: BigInt): Boolean = rs1 < rs2
  }
  case class BGE() extends BType {
    val uop = SingleDecoding(M"-----------------101-----1100011")
    override def branchOp(rs1: BigInt, rs2: BigInt): Boolean = signed(rs1) >= signed(rs2)
  }
  case class BGEU() extends BType {
    val uop = SingleDecoding(M"-----------------111-----1100011")
    override def branchOp(rs1: BigInt, rs2: BigInt): Boolean = rs1 >= rs2
  }

  abstract class Load() extends VortexInstr with ThreadIndependentInstructionModel[VortexSimContext]{
    val RS1 = registerOperand(Vortex.RS1, MultiRange(15 to 19))
    val RD = registerOperand(Vortex.RD, MultiRange(7 to 11))
    val IMM = registerOperand(IMM_I, MultiRange(20 to 31))
  }

  case class LW() extends Load() {
    val uop = SingleDecoding(M"-----------------010-----0000011")
    override def threadSim(warpId: Int, threadId: Int)(implicit ctx: VortexSimContext): Unit = {
      val rs1Value = ctx.regfile.read(warpId)(threadId)(RS1.addr)
      val offset = signed(IMM.value, width=12)
      val addr = rs1Value + offset
      assert(addr % 4 == 0)
      val rdValue = ctx.dCache.read(addr.toLong, 4)
      ctx.regfile.write(warpId)(threadId)(RD.addr, rdValue)
    }
  }

  case class LB() extends Load() {
    val uop = SingleDecoding(M"-----------------000-----0000011")
    override def threadSim(warpId: Int, threadId: Int)(implicit ctx: VortexSimContext): Unit = {
      val rs1Value = ctx.regfile.read(warpId)(threadId)(RS1.addr)
      val offset = signed(IMM.value, width=12)
      val addr = rs1Value + offset
      val value = ctx.dCache.read(addr.toLong, 1)
      val rdValue = unsigned(signed(value, width=8) , width=32)
      ctx.regfile.write(warpId)(threadId)(RD.addr, rdValue)
    }
  }

  case class LBU() extends Load() {
    val uop = SingleDecoding(M"-----------------100-----0000011")
    override def threadSim(warpId: Int, threadId: Int)(implicit ctx: VortexSimContext): Unit = {
      val rs1Value = ctx.regfile.read(warpId)(threadId)(RS1.addr)
      val offset = signed(IMM.value, width=12)
      val addr = rs1Value + offset
      val rdValue = ctx.dCache.read(addr.toLong, 1)
      ctx.regfile.write(warpId)(threadId)(RD.addr, rdValue)
    }
  }

  case class LH() extends Load() {
    val uop = SingleDecoding(M"-----------------001-----0000011")
    override def threadSim(warpId: Int, threadId: Int)(implicit ctx: VortexSimContext): Unit = {
      val rs1Value = ctx.regfile.read(warpId)(threadId)(RS1.addr)
      val offset = signed(IMM.value, width=12)
      val addr = rs1Value + offset
      assert(addr % 2 == 0)
      val value = ctx.dCache.read(addr.toLong, 2)
      val rdValue = unsigned(signed(value, width=16) , width=32)
      ctx.regfile.write(warpId)(threadId)(RD.addr, rdValue)
    }
  }

  case class LHU() extends Load() {
    val uop = SingleDecoding(M"-----------------101-----0000011")
    override def threadSim(warpId: Int, threadId: Int)(implicit ctx: VortexSimContext) : Unit = {
      val rs1Value = ctx.regfile.read(warpId)(threadId)(RS1.addr)
      val offset = signed(IMM.value, width=12)
      val addr = rs1Value + offset
      assert(addr % 2 == 0)
      val rdValue = ctx.dCache.read(addr.toLong, 2)
      ctx.regfile.write(warpId)(threadId)(RD.addr, rdValue)
    }
  }

  abstract class Store() extends VortexInstr with ThreadIndependentInstructionModel[VortexSimContext]{
    val RS1 = registerOperand(Vortex.RS1, MultiRange(15 to 19))
    val RS2 = registerOperand(Vortex.RS2, MultiRange(20 to 24))
    val IMM = registerOperand(IMM_I, MultiRange(Seq(7 to 11, 25 to 31)))
  }

  case class SW() extends Store() {
    val uop = SingleDecoding(M"-----------------010-----0100011")
    override def threadSim(warpId: Int, threadId: Int)(implicit ctx: VortexSimContext): Unit = {
      val rs1Value = ctx.regfile.read(warpId)(threadId)(RS1.addr)
      val rs2Value = ctx.regfile.read(warpId)(threadId)(RS2.addr)
      val offset = signed(IMM.value, width=12)
      val addr = rs1Value + offset
      assert(addr % 4 == 0)
      ctx.dCache.write(addr.toLong, 4, rs2Value)
    }
  }

  case class SH() extends Store() {
    val uop = SingleDecoding(M"-----------------001-----0100011")
    override def threadSim(warpId: Int, threadId: Int)(implicit ctx: VortexSimContext): Unit = {
      val rs1Value = ctx.regfile.read(warpId)(threadId)(RS1.addr)
      val rs2Value = ctx.regfile.read(warpId)(threadId)(RS2.addr)
      val offset = signed(IMM.value, width=12)
      val addr = rs1Value + offset
      assert(addr % 2 == 0)
      ctx.dCache.write(addr.toLong, 2, rs2Value)
    }
  }

  case class SB() extends Store() {
    val uop = SingleDecoding(M"-----------------000-----0100011")
    override def threadSim(warpId: Int, threadId: Int)(implicit ctx: VortexSimContext): Unit = {
      val rs1Value = ctx.regfile.read(warpId)(threadId)(RS1.addr)
      val rs2Value = ctx.regfile.read(warpId)(threadId)(RS2.addr)
      val offset = signed(IMM.value, width=12)
      val addr = rs1Value + offset
      ctx.dCache.write(addr.toLong, 1, rs2Value)
    }
  }

  case class AUIPC() extends VortexInstr with ThreadIndependentInstructionModel[VortexSimContext] {
    val uop = SingleDecoding(M"-------------------------0010111")
    val RD = registerOperand(Vortex.RD, MultiRange(7 to 11))
    val IMM = registerOperand(IMM_L, MultiRange(12 to 31))
    override def threadSim(warpId: Int, threadId: Int)(implicit ctx: VortexSimContext): Unit = {
      val pc = ctx.schedule.warpPCs(warpId).get
      val newValue = pc + (IMM.value << 12)
      ctx.regfile.write(warpId)(threadId)(RD.addr, newValue)
    }
  }

  case class LUI() extends VortexInstr with ThreadIndependentInstructionModel[VortexSimContext] {
    val uop = SingleDecoding(M"-------------------------0110111")
    val RD = registerOperand(Vortex.RD, MultiRange(7 to 11))
    val IMM = registerOperand(IMM_L, MultiRange(12 to 31))
    override def threadSim(warpId: Int, threadId: Int)(implicit ctx: VortexSimContext): Unit = {
        val newValue = IMM.value << 12
        ctx.regfile.write(warpId)(threadId)(RD.addr, newValue)
    }
   }

  def getLastActiveThreadIndex(threadMasks: Seq[Boolean]): Int = threadMasks.lastIndexWhere(x=>x) max 0

  case class TMC() extends VortexInstr with WarpIndependentInstructionModel[VortexSimContext] with WarpCtrlInstr {
    val RS1 = registerOperand(Vortex.RS1,  MultiRange(15 to 19))
    val uop = SingleDecoding(M"0000000----------100-----0001011") //TODO: TMC uop
    override def warpSim(warpId: Int)(implicit ctx: VortexSimContext): Unit = {
      val schedule = ctx.schedule
      val oldTMasks = schedule.activeThreads(warpId).map(_.get)
      val lastActiveThreadIndex = getLastActiveThreadIndex(oldTMasks)

      val newTmasks = ctx.regfile.read(warpId)(lastActiveThreadIndex)(RS1.addr)
      for(i <- 0 until ctx.schedule.activeThreads(warpId).length){
        val newTMask = ((newTmasks >> i) & 1) == 1
        schedule.activeThreads(warpId)(i).update(newTMask)
      }
      if(newTmasks == 0) schedule.activeWarps(warpId).update(false)
    }
  }

  case class WSPAWN() extends VortexInstr with WarpIndependentInstructionModel[VortexSimContext] with WarpCtrlInstr {
    val RS1 = registerOperand(Vortex.RS1,  MultiRange(15 to 19))
    val RS2 = registerOperand(Vortex.RS2,  MultiRange(20 to 24))
    val uop = SingleDecoding(M"0001000----------100-----0001011")
    override def warpSim(warpId: Int)(implicit ctx: VortexSimContext): Unit = {
      val schedule = ctx.schedule
      val oldTMasks = schedule.activeThreads(warpId)
      val lastActiveThreadIndex = getLastActiveThreadIndex(oldTMasks.map(_.get))

      val newActiveWarpNum = mask(ctx.regfile.read(warpId)(lastActiveThreadIndex)(RS1.addr), width = log2Up(ctx.gp.warpNum)).toInt
      val newPC = mask(ctx.regfile.read(warpId)(lastActiveThreadIndex)(RS2.addr) >> 1, width = ctx.gp.pcWidth).toLong

      breakable {
        while (true) {
          val oldWarps = schedule.activeWarps.map(a => if (a.get) 1 else 0).sum
          if (oldWarps == 1) {
            for (i <- (0 until ctx.gp.warpNum) if i != warpId) {
              if (i < newActiveWarpNum) {
                schedule.activeWarps(i).update(i < newActiveWarpNum)
                schedule.warpPCs(i).update(newPC)
                for(j <- 0 until ctx.gp.threadNumPerWarp){
                  schedule.activeThreads(i)(j).update(j == 0)
                }
              } else {
                schedule.activeWarps(i).update(false)
              }
            }
            break
          } else {
            Thread.`yield`()
          }
        }
      }
    }
  }

  val SPLIT_IS_NEG = ImmOperand(1)
  case class SPLIT() extends VortexInstr with WarpIndependentInstructionModel[VortexSimContext] with WarpCtrlInstr {
    val RS1 = registerOperand(Vortex.RS1,  MultiRange(15 to 19))
    val RD = registerOperand(Vortex.RD,  MultiRange(7 to 11))
    val IS_NEG = registerOperand(SPLIT_IS_NEG, MultiRange(20 to 20))
    val uop = SingleDecoding(M"0000000----------000-----0001011")
    override def warpSim(warpId: Int)(implicit ctx: VortexSimContext): Unit = {
      import ctx._
      val oldThreadMasks = schedule.activeThreads(warpId).map(_.get)
      val lastActiveThreadIndex = getLastActiveThreadIndex(oldThreadMasks)
      val cond = ctx.regfile.read(warpId)(lastActiveThreadIndex)(RS1.addr)
      val conds = for(i <- 0 until ctx.gp.threadNumPerWarp) yield {
        (IS_NEG.value != 0) ^ (((cond >> i) & 1) == 1)
      }
      val thenMasks = conds.lazyZip(oldThreadMasks).map(_ && _)
      val elseMasks = conds.lazyZip(oldThreadMasks).map(!_ && _)

      val isDvg = thenMasks.exists(x=>x) && elseMasks.exists(x=>x)
      val pushPtr = ipdomStack.getPushPtr(warpId)
      val nextPC = schedule.warpPCs(warpId).get + gp.instrByte
      if(isDvg){
        ipdomStack.push(warpId,
          IPDOMItem(nextPC = nextPC + gp.instrByte,
            nextThreadMask = elseMasks, isLast = false))
        schedule.warpPCs(warpId).update(nextPC)
        schedule.activeThreads(warpId).lazyZip(thenMasks).foreach(_.update(_))
      }else {
        schedule.warpPCs(warpId).update(if (thenMasks.exists(x => x)) nextPC else nextPC + gp.instrByte)
      }
    }
  }

  case class JOIN() extends VortexInstr with WarpIndependentInstructionModel[VortexSimContext] with WarpCtrlInstr {
    val RS1 = registerOperand(Vortex.RS1,  MultiRange(15 to 19))
    val uop = SingleDecoding(M"0000000----------001-----0001011")
    override def warpSim(warpId: Int)(implicit ctx: VortexSimContext): Unit = {
      import ctx._
      val popPtr = ipdomStack.getPopPtr(warpId)

      val oldThreadMasks = schedule.activeThreads(warpId).map(_.get)
      val rs1Value = ctx.regfile.read(warpId)(getLastActiveThreadIndex(oldThreadMasks))(RS1.addr)
      val isDvg = popPtr == rs1Value
      if(isDvg){
        val item = ipdomStack.pop(warpId)
        if(!item.isLast){
          ipdomStack.push(warpId, IPDOMItem( nextPC = schedule.warpPCs(warpId).get,
            nextThreadMask = item.nextThreadMask.lazyZip(oldThreadMasks).map(_ || _) , isLast = true))
        }
        schedule.warpPCs(warpId).update(item.nextPC)
        schedule.activeThreads(warpId).lazyZip(item.nextThreadMask).foreach(_.update(_))
      } // else do nothing
    }
  }
  /*
  val PRED_NEG = ImmOperand(1)
  case class PRED() extends VortexInstr with WarpIndependentInstructionModel[VortexSimContext] {
    val RS1 = registerOperand(Vortex.RS1,  MultiRange(15 to 19))
    val RS2 = registerOperand(Vortex.RS2,  MultiRange(20 to 24))
    val NEG = registerOperand(PRED_NEG,  MultiRange(7 to 7))
    val uop = SingleDecoding(M"0001000----------000-----0000011")
    override def warpSim(warpId: Int)(implicit ctx: VortexSimContext): Unit = ???
  }*/
}

