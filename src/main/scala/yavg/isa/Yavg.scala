package yavg.isa

import spinal.core.{AreaRoot, LiteralBuilder, log2Up}
import spinal.lib.bus.misc.SizeMapping
import yavg.{YavgCoreParam, YavgSocketParam, YavgTopParam}
import yavg.rtl.lib.MultiRange
import yavg.lib.BigIntUtil._

import scala.util.control.Breaks.{break, breakable}
import yavg.emu.ctx.Context
import yavg.emu.ctx.core.{BarrierPlugin, RegFilePlugin, RegFileService, RegFileTracePlugin, SchedulePlugin, SimtStackPlugin}
import yavg.emu.ctx.mem.{MemPlugin, MemWithPeripheralPlugin, Uart}

import scala.collection.mutable.ArrayBuffer

//trait VortexSimContext extends BasicSimContext {
//
//
//  val cp: YavgCoreParam
//  val regfile: RegFileEmu
//  val ipdomStack: SimtStackEmu[IPDOMItem]
//}

case class IPDOMItem(nextPC:Long, nextThreadMask:Seq[Boolean], isLast: Boolean)

class YavgCoreContext(val cp:YavgCoreParam) extends Context {
  host.services.addOne(cp)
  val uart = new Uart(SizeMapping(0xffff_0000L, 32))
  val plugins = List(
    new RegFilePlugin(cp.warpNum, cp.threadNumPerWarp, cp.gpRegisterNum, 32),
    new RegFileTracePlugin(cp.warpNum, cp.threadNumPerWarp, cp.gpRegisterNum, 32).withPriority(1),
    new SchedulePlugin(cp),
    new SimtStackPlugin[IPDOMItem](cp),
    new MemWithPeripheralPlugin(uart :: Nil),
    new BarrierPlugin(cp.warpNum/2),
  )
  plugins.foreach(_.setHost(host))
}

class YavgSocketContext(val sp: YavgSocketParam) extends YavgCoreContext(sp.coreParam)

class YavgTopContext(val tp: YavgTopParam) extends YavgCoreContext(tp.socketParam.coreParam)

object Yavg extends AreaRoot{
  val RS1 = RegSrcOperand(dataWidth = 32, addrWidth = 5)
  val RS2 = RegSrcOperand(dataWidth = 32, addrWidth = 5)
  val IMM_I = ImmOperand(dataWidth = 12)
  val IMM_L = ImmOperand(dataWidth = 20)
  val RD = RegDstOperand(dataWidth = 32, addrWidth = 5)

  protected abstract class VortexInstr extends Instruction {
    override val width: Int = 32

  }

  trait WarpCtrlInstr


  abstract class RType extends VortexInstr with ThreadIndependentInstructionModel {
    val RS1 = registerOperand(Yavg.RS1, MultiRange(15 to 19))
    val RS2 = registerOperand(Yavg.RS2,  MultiRange(20 to 24))
    val RD = registerOperand(Yavg.RD, MultiRange(7 to 11))

    def simOp(rs1: BigInt, rs2: BigInt): BigInt
    override def threadSim(warpId:Int, threadId: Int)(implicit ctx: Context): Unit = {
      val reg = ctx.host[RegFileService]
      val rs1Value = reg.read(warpId)(threadId)(RS1.addr)
      val rs2Value = reg.read(warpId)(threadId)(RS2.addr)
      val rdValue = unsigned(simOp(rs1Value, rs2Value), width=32)
      reg.write(warpId)(threadId)(RD.addr, rdValue)
    }
  }

  abstract class IType extends VortexInstr with ThreadIndependentInstructionModel {
    val RS1 = registerOperand(Yavg.RS1,  MultiRange(15 to 19))
    val RD = registerOperand(Yavg.RD, MultiRange(7 to 11))
    val IMM = registerOperand(Yavg.IMM_I, MultiRange(20 to 31))

    def simOp(rs1: BigInt, imm: BigInt): BigInt
    override def threadSim(warpId:Int, threadId: Int)(implicit ctx: Context): Unit = {
      val reg = ctx.host[RegFileService]
      val rs1Value = reg.read(warpId)(threadId)(RS1.addr)
      val rdValue = unsigned(simOp(rs1Value, IMM.value), width=32)
      reg.write(warpId)(threadId)(RD.addr, rdValue)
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
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = (signed(rs1, width=32) * signed(rs2, width=32)) & 0xffffffffL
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

  case class DIV() extends RType {
    val uop = SingleDecoding(M"0000001----------100-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = {
      // RISC-V spec: DIV by zero returns -1, overflow returns MIN_INT
      if (rs2 == 0) BigInt("FFFFFFFF", 16)  // -1
      else if (rs1 == 0x80000000L && rs2 == BigInt(-1)) 0x80000000L  // MIN_INT
      else (signed(rs1, width=32) / signed(rs2, width=32)) & 0xffffffffL
    }
  }

  case class DIVU() extends RType {
    val uop = SingleDecoding(M"0000001----------101-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = {
      // RISC-V spec: DIVU by zero returns 2^32-1
      if (rs2 == 0) 0xffffffffL
      else (rs1 / rs2) & 0xffffffffL
    }
  }

  case class REM() extends RType {
    val uop = SingleDecoding(M"0000001----------110-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = {
      // RISC-V spec: REM by zero returns dividend, overflow returns 0
      if (rs2 == 0) rs1 & 0xffffffffL  // return dividend
      else if (rs1 == 0x80000000L && rs2 == BigInt(-1)) 0  // overflow
      else (signed(rs1, width=32) % signed(rs2, width=32)) & 0xffffffffL
    }
  }

  case class REMU() extends RType {
    val uop = SingleDecoding(M"0000001----------111-----0110011")
    override def simOp(rs1: BigInt, rs2: BigInt): BigInt = {
      // RISC-V spec: REMU by zero returns dividend
      if (rs2 == 0) rs1 & 0xffffffffL  // return dividend
      else (rs1 % rs2) & 0xffffffffL
    }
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
  abstract class ShiftIType extends VortexInstr with ThreadIndependentInstructionModel {
    val RS1 = registerOperand(Yavg.RS1,  MultiRange(15 to 19))
    val RD = registerOperand(Yavg.RD, MultiRange(7 to 11))
    val IMM = registerOperand(IMM_SHIFTI, MultiRange(20 to 24))

    def simOp(rs1: BigInt, imm: BigInt): BigInt
    override def threadSim(warpId:Int, threadId: Int)(implicit ctx: Context): Unit = {
      val reg = ctx.host[RegFileService]
      val rs1Value = reg.read(warpId)(threadId)(RS1.addr)
      val rdValue = unsigned(simOp(rs1Value, IMM.value), width=32)
      reg.write(warpId)(threadId)(RD.addr, rdValue)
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

  case class JAL() extends VortexInstr with WarpIndependentInstructionModel {
    val uop = SingleDecoding(M"-------------------------1101111")
    val RD = registerOperand(Yavg.RD, MultiRange(7 to 11))
    val IMM = registerOperand(IMM_L, MultiRange(21 to 30, 20 to 20, 12 to 19, 31 to 31))
    override def warpSim(warpId: Int)(implicit ctx: Context): Unit = {
      val sch = ctx.host[SchedulePlugin]
      val reg = ctx.host[RegFileService]
      val cp = ctx.host[YavgCoreParam]

      val pc = sch.warpPCs(warpId).get
      val newPC = pc + signed(IMM.value, width=20) * 2
      assert(newPC % cp.instrByte == 0)
      val threadMasks = sch.activeThreads(warpId).map(_.get)
      for (threadId <- 0 until threadMasks.length) {
        if(threadMasks(threadId)) reg.write(warpId)(threadId)(RD.addr, pc + 4)
      }
      sch.warpPCs(warpId).update(newPC.toLong)
    }
  }

  case class JALR() extends VortexInstr with WarpIndependentInstructionModel {
    val uop = SingleDecoding(M"-----------------000-----1100111")
    val RS1 = registerOperand(Yavg.RS1,  MultiRange(15 to 19))
    val RD = registerOperand(Yavg.RD, MultiRange(7 to 11))
    val IMM = registerOperand(IMM_I, MultiRange(20 to 31))
    override def warpSim(warpId: Int)(implicit ctx: Context): Unit = {
      val sch = ctx.host[SchedulePlugin]
      val reg = ctx.host[RegFileService]
      val cp = ctx.host[YavgCoreParam]

      val pc = sch.warpPCs(warpId).get
      val threadMasks = sch.activeThreads(warpId).map(_.get)
      val lastActiveThreadIndex = getLastActiveThreadIndex(threadMasks)
      val newPC = reg.read(warpId)(lastActiveThreadIndex)(RS1.addr) + signed(IMM.value, width=12)
      assert(newPC % cp.instrByte == 0, f"jalr target address ${newPC} must be aligned to instruction byte")
      for (threadId <- 0 until threadMasks.length) {
        if(threadMasks(threadId)) reg.write(warpId)(threadId)(RD.addr, pc + 4)
      }
      sch.warpPCs(warpId).update(newPC.toLong)
    }
  }

  //case class CSRRW() extends IType with ThreadIndependentInstructionModel[VortexSimContext] {
  //  val uop = SingleDecoding(M"-----------------001-----1110011")
  //  override def simOp(rs1: BigInt, imm: BigInt): BigInt = ???
  //  override def threadSim(warpId:Int, threadId: Int)(implicit ctx: VortexSimContext): Unit = {
  //    throw new NotImplementedError("CSRRW is not implemented")
  //  }
  //}

  /** Named CSR addresses for YAVG. */
  object CSR {
    val TID   = 0xCC0 // thread ID within warp
    val WID   = 0xCC1 // warp ID within core
    val TMASK = 0xCC4 // active thread mask of current warp
    val GID   = 0xF14 // global thread ID (warpId * threadNumPerWarp + threadId)
    val ALL   = IndexedSeq(TID, WID, TMASK, GID)
  }

  private def readCsr(addr: Int, warpId: Int, threadId: Int)(implicit ctx: Context): Int = {
    val cp = ctx.host[YavgCoreParam]
    addr match {
      case CSR.TID   => threadId
      case CSR.WID   => warpId
      case CSR.TMASK => ctx.host[SchedulePlugin].activeThreadMask(warpId)
      case CSR.GID   => warpId * cp.threadNumPerWarp + threadId
    }
  }

  case class CSRRS() extends IType with ThreadIndependentInstructionModel {
    val uop = SingleDecoding(M"-----------------010-----1110011")
    override def simOp(rs1: BigInt, imm: BigInt): BigInt = ???
    override def threadSim(warpId: Int, threadId: Int)(implicit ctx: Context): Unit = {
      val reg = ctx.host[RegFileService]
      assert(RS1.addr == 0, "csrrs only support rs=0")
      reg.write(warpId)(threadId)(RD.addr, readCsr(IMM.value.toInt, warpId, threadId))
    }
  }

  case class CSRRC() extends IType with ThreadIndependentInstructionModel {
    val uop = SingleDecoding(M"-----------------011-----1110011")
    override def simOp(rs1: BigInt, imm: BigInt): BigInt = ???
    override def threadSim(warpId: Int, threadId: Int)(implicit ctx: Context): Unit = {
      val reg = ctx.host[RegFileService]
      assert(RS1.addr == 0, "csrrc only support rs=0")
      reg.write(warpId)(threadId)(RD.addr, readCsr(IMM.value.toInt, warpId, threadId))
    }
  }

  abstract class BType extends VortexInstr with WarpIndependentInstructionModel {
    val RS1 = registerOperand(Yavg.RS1, MultiRange(15 to 19))
    val RS2 = registerOperand(Yavg.RS2, MultiRange(20 to 24))
    val IMM = registerOperand(IMM_I, MultiRange(8 to 11, 25 to 30, 7 to 7, 31 to 31))
    def branchOp(rs1:BigInt, rs2:BigInt) : Boolean
    override def warpSim(warpId: Int)(implicit ctx: Context): Unit = {

      val sch = ctx.host[SchedulePlugin]
      val reg = ctx.host[RegFileService]
      val cp = ctx.host[YavgCoreParam]

      val pc = sch.warpPCs(warpId).get
      val offset = signed(IMM.value, width=12) * 2
      val newPC = pc + offset
      assert(newPC % 4 == 0, "branch offset must be aligned to 4")
      val threadMasks = sch.activeThreads(warpId).map(_.get)
      val enables = (0 until cp.threadNumPerWarp).collect{
        case i if threadMasks(i) => {
          val rs1Value = reg.read(warpId)(i)(RS1.addr)
          val rs2Value = reg.read(warpId)(i)(RS2.addr)
          branchOp(rs1Value, rs2Value)
        }
      }
      assert(enables.forall(_ == enables.head))
      if(enables.head) {
        sch.warpPCs(warpId).update(newPC.toLong)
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

  abstract class Load() extends VortexInstr with ThreadIndependentInstructionModel{
    val RS1 = registerOperand(Yavg.RS1, MultiRange(15 to 19))
    val RD = registerOperand(Yavg.RD, MultiRange(7 to 11))
    val IMM = registerOperand(IMM_I, MultiRange(20 to 31))
  }

  case class LW() extends Load() {
    val uop = SingleDecoding(M"-----------------010-----0000011")
    override def threadSim(warpId: Int, threadId: Int)(implicit ctx: Context): Unit = {
      val reg = ctx.host[RegFileService]
      val mem = ctx.host[MemPlugin]

      val rs1Value = reg.read(warpId)(threadId)(RS1.addr)
      val offset = signed(IMM.value, width=12)
      val addr = rs1Value + offset
      assert(addr % 4 == 0)
      val rdValue = mem.read(addr.toLong, 4)
      reg.write(warpId)(threadId)(RD.addr, rdValue)
    }
  }

  case class LB() extends Load() {
    val uop = SingleDecoding(M"-----------------000-----0000011")
    override def threadSim(warpId: Int, threadId: Int)(implicit ctx: Context): Unit = {

      val reg = ctx.host[RegFileService]
      val mem = ctx.host[MemPlugin]

      val rs1Value = reg.read(warpId)(threadId)(RS1.addr)
      val offset = signed(IMM.value, width=12)
      val addr = rs1Value + offset
      val value = mem.read(addr.toLong, 1)
      val rdValue = unsigned(signed(value, width=8) , width=32)
      reg.write(warpId)(threadId)(RD.addr, rdValue)
    }
  }

  case class LBU() extends Load() {
    val uop = SingleDecoding(M"-----------------100-----0000011")
    override def threadSim(warpId: Int, threadId: Int)(implicit ctx: Context): Unit = {
      val reg = ctx.host[RegFileService]
      val mem = ctx.host[MemPlugin]

      val rs1Value = reg.read(warpId)(threadId)(RS1.addr)
      val offset = signed(IMM.value, width=12)
      val addr = rs1Value + offset
      val rdValue = mem.read(addr.toLong, 1)
      reg.write(warpId)(threadId)(RD.addr, rdValue)
    }
  }

  case class LH() extends Load() {
    val uop = SingleDecoding(M"-----------------001-----0000011")
    override def threadSim(warpId: Int, threadId: Int)(implicit ctx: Context): Unit = {
      val reg = ctx.host[RegFileService]
      val mem = ctx.host[MemPlugin]

      val rs1Value = reg.read(warpId)(threadId)(RS1.addr)
      val offset = signed(IMM.value, width=12)
      val addr = rs1Value + offset
      assert(addr % 2 == 0)
      val value = mem.read(addr.toLong, 2)
      val rdValue = unsigned(signed(value, width=16) , width=32)
      reg.write(warpId)(threadId)(RD.addr, rdValue)
    }
  }

  case class LHU() extends Load() {
    val uop = SingleDecoding(M"-----------------101-----0000011")
    override def threadSim(warpId: Int, threadId: Int)(implicit ctx: Context) : Unit = {
      val reg = ctx.host[RegFileService]
      val mem = ctx.host[MemPlugin]

      val rs1Value = reg.read(warpId)(threadId)(RS1.addr)
      val offset = signed(IMM.value, width=12)
      val addr = rs1Value + offset
      assert(addr % 2 == 0)
      val rdValue = mem.read(addr.toLong, 2)
      reg.write(warpId)(threadId)(RD.addr, rdValue)
    }
  }

  abstract class Store() extends VortexInstr with ThreadIndependentInstructionModel{
    val RS1 = registerOperand(Yavg.RS1, MultiRange(15 to 19))
    val RS2 = registerOperand(Yavg.RS2, MultiRange(20 to 24))
    val IMM = registerOperand(IMM_I, MultiRange(Seq(7 to 11, 25 to 31)))
  }

  case class SW() extends Store() {
    val uop = SingleDecoding(M"-----------------010-----0100011")
    override def threadSim(warpId: Int, threadId: Int)(implicit ctx: Context): Unit = {
      val reg = ctx.host[RegFileService]
      val mem = ctx.host[MemPlugin]

      val rs1Value = reg.read(warpId)(threadId)(RS1.addr)
      val rs2Value = reg.read(warpId)(threadId)(RS2.addr)
      val offset = signed(IMM.value, width=12)
      val addr = rs1Value + offset
      assert(addr % 4 == 0)
      mem.write(addr.toLong, 4, rs2Value)
    }
  }

  case class SH() extends Store() {
    val uop = SingleDecoding(M"-----------------001-----0100011")
    override def threadSim(warpId: Int, threadId: Int)(implicit ctx: Context): Unit = {
      val reg = ctx.host[RegFileService]
      val mem = ctx.host[MemPlugin]

      val rs1Value = reg.read(warpId)(threadId)(RS1.addr)
      val rs2Value = reg.read(warpId)(threadId)(RS2.addr)
      val offset = signed(IMM.value, width=12)
      val addr = rs1Value + offset
      assert(addr % 2 == 0)
      mem.write(addr.toLong, 2, rs2Value)
    }
  }

  case class SB() extends Store() {
    val uop = SingleDecoding(M"-----------------000-----0100011")
    override def threadSim(warpId: Int, threadId: Int)(implicit ctx: Context): Unit = {
      val reg = ctx.host[RegFileService]
      val mem = ctx.host[MemPlugin]

      val rs1Value = reg.read(warpId)(threadId)(RS1.addr)
      val rs2Value = reg.read(warpId)(threadId)(RS2.addr)
      val offset = signed(IMM.value, width=12)
      val addr = rs1Value + offset
      mem.write(addr.toLong, 1, rs2Value)
    }
  }

  case class FENCE() extends VortexInstr with ThreadIndependentInstructionModel {
    val uop = SingleDecoding(M"000011111111-----000-----0001111")
    override def threadSim(warpId: Int, threadId: Int)(implicit ctx: Context): Unit = {
      // do nothing because memory order of simulation is sequential
      // read addr 0 to make sure trace is the same as  hardware
      val mem = ctx.host[MemPlugin]
      mem.read(0, 0)
    }
  }

  case class AUIPC() extends VortexInstr with ThreadIndependentInstructionModel {
    val uop = SingleDecoding(M"-------------------------0010111")
    val RD = registerOperand(Yavg.RD, MultiRange(7 to 11))
    val IMM = registerOperand(IMM_L, MultiRange(12 to 31))
    override def threadSim(warpId: Int, threadId: Int)(implicit ctx: Context): Unit = {
      val sch = ctx.host[SchedulePlugin]
      val reg = ctx.host[RegFileService]
      val cp = ctx.host[YavgCoreParam]

      val pc = sch.warpPCs(warpId).get
      val newValue = mask(pc + (IMM.value << 12), width = cp.xlen)
      reg.write(warpId)(threadId)(RD.addr, newValue)
    }
  }

  case class LUI() extends VortexInstr with ThreadIndependentInstructionModel {
    val uop = SingleDecoding(M"-------------------------0110111")
    val RD = registerOperand(Yavg.RD, MultiRange(7 to 11))
    val IMM = registerOperand(IMM_L, MultiRange(12 to 31))
    override def threadSim(warpId: Int, threadId: Int)(implicit ctx: Context): Unit = {
      val reg = ctx.host[RegFileService]

      val newValue = IMM.value << 12
      reg.write(warpId)(threadId)(RD.addr, newValue)
    }
   }

  def getLastActiveThreadIndex(threadMasks: Seq[Boolean]): Int = threadMasks.lastIndexWhere(x=>x) max 0

  case class TMC() extends VortexInstr with WarpIndependentInstructionModel with WarpCtrlInstr {
    val RS1 = registerOperand(Yavg.RS1,  MultiRange(15 to 19))
    val uop = SingleDecoding(M"0000000----------100-----0001011") //TODO: TMC uop
    override def warpSim(warpId: Int)(implicit ctx: Context): Unit = {
      val sch = ctx.host[SchedulePlugin]
      val reg = ctx.host[RegFileService]

      val oldTMasks = sch.activeThreads(warpId).map(_.get)
      val lastActiveThreadIndex = getLastActiveThreadIndex(oldTMasks)

      val newTmasks = reg.read(warpId)(lastActiveThreadIndex)(RS1.addr)
      for(i <- 0 until sch.activeThreads(warpId).length){
        val newTMask = ((newTmasks >> i) & 1) == 1
        sch.activeThreads(warpId)(i).update(newTMask)
      }
      if(newTmasks == 0) sch.activeWarps(warpId).update(false)
    }
  }

  case class WSPAWN() extends VortexInstr with WarpIndependentInstructionModel with WarpCtrlInstr {
    val RS1 = registerOperand(Yavg.RS1,  MultiRange(15 to 19))
    val RS2 = registerOperand(Yavg.RS2,  MultiRange(20 to 24))
    val uop = SingleDecoding(M"0001000----------100-----0001011")
    override def warpSim(warpId: Int)(implicit ctx: Context): Unit = {
      val sch = ctx.host[SchedulePlugin]
      val reg = ctx.host[RegFileService]
      val cp = ctx.host[YavgCoreParam]

      val oldTMasks = sch.activeThreads(warpId)
      val lastActiveThreadIndex = getLastActiveThreadIndex(oldTMasks.map(_.get))

      val newActiveWarpNum = reg.read(warpId)(lastActiveThreadIndex)(RS1.addr)
      assert(newActiveWarpNum <= cp.warpNum, s"new warpNum ${newActiveWarpNum} must be less than ${cp.warpNum}")

      val newPC = mask(reg.read(warpId)(lastActiveThreadIndex)(RS2.addr), width = cp.pcWidth).toLong

      breakable {
        while (true) {
          val oldWarps = sch.activeWarps.map(a => if (a.get) 1 else 0).sum
          if (oldWarps == 1) {
            for (i <- (0 until cp.warpNum) if i != warpId) {
              if (i < newActiveWarpNum) {
                sch.activeWarps(i).update(true)
                sch.warpPCs(i).update(newPC, bySelf = false)
                for(j <- 0 until cp.threadNumPerWarp){
                  sch.activeThreads(i)(j).update(j == 0)
                }
              } else {
                sch.activeWarps(i).update(false)
              }
            }
            break
          } else {
            sch.`yield`()
          }
        }
      }
    }
  }

  case class SPLIT() extends VortexInstr with WarpIndependentInstructionModel with WarpCtrlInstr {
    val RS1 = registerOperand(Yavg.RS1,  MultiRange(15 to 19))
    val RS2 = registerOperand(Yavg.RS2,  MultiRange(20 to 24))
    val RD = registerOperand(Yavg.RD,  MultiRange(7 to 11))
    val uop = SingleDecoding(M"0000000----------000-----0001011")
    override def warpSim(warpId: Int)(implicit ctx: Context): Unit = {
      val sch = ctx.host[SchedulePlugin]
      val reg = ctx.host[RegFileService]
      val cp = ctx.host[YavgCoreParam]
      val ipdomStack = ctx.host[SimtStackPlugin[IPDOMItem]]
      val pc = sch.warpPCs(warpId).get

      val oldThreadMasks = sch.activeThreads(warpId).map(_.get)

      val conds = for(i <- 0 until cp.threadNumPerWarp) yield {
         (reg.read(warpId)(i)(RS1.addr) & 1) == 1
      }
      val thenMasks = conds.lazyZip(oldThreadMasks).map(_ && _)
      val elseMasks = conds.lazyZip(oldThreadMasks).map(!_ && _)

      val lastActiveThreadIndex = getLastActiveThreadIndex(oldThreadMasks)
      val isDvg = thenMasks.exists(x=>x) && elseMasks.exists(x=>x)
      val elsePC = reg.read(warpId)(lastActiveThreadIndex)(RS2.addr).toLong

      for(i <- 0 until cp.threadNumPerWarp){
        if(oldThreadMasks(i)){
          assert(reg.read(warpId)(i)(RS2.addr) == elsePC, "the branch's else target divaricated")
        }
      }

      for(i <- 0 until cp.threadNumPerWarp if oldThreadMasks(i)){
        reg.write(warpId)(i)(RD.addr, if(isDvg) 1 else 0)
      }

      if(isDvg){
        ipdomStack.push(warpId,
          IPDOMItem(nextPC = pc + cp.instrByte,
            nextThreadMask = elseMasks, isLast = false))
        sch.activeThreads(warpId).lazyZip(thenMasks).foreach(_.update(_))
      }
    }
  }

  case class JOIN() extends VortexInstr with WarpIndependentInstructionModel with WarpCtrlInstr {
    val uop = SingleDecoding(M"0000000----------001-----0001011")
    val RS1 = registerOperand(Yavg.RS1,  MultiRange(15 to 19))
    override def warpSim(warpId: Int)(implicit ctx: Context): Unit = {
      import ctx._
      val sch = ctx.host[SchedulePlugin]
      val reg = ctx.host[RegFileService]
      val cp = ctx.host[YavgCoreParam]
      val ipdomStack = ctx.host[SimtStackPlugin[IPDOMItem]]
      val ipdomLength = ipdomStack.length(warpId)

      val oldThreadMasks = sch.activeThreads(warpId).map(_.get)
      val lastActiveThreadIndex = getLastActiveThreadIndex(oldThreadMasks)
      val isDvg = reg.read(warpId)(lastActiveThreadIndex)(RS1.addr) != 0
      val pc = sch.warpPCs(warpId).get

      if(isDvg){ // is dvg
        for(i <- 0 until cp.threadNumPerWarp if oldThreadMasks(i)){
          assert((reg.read(warpId)(i)(RS1.addr) != 0) == isDvg, "the branch's join target divaricated")
        }
        val item = ipdomStack.pop(warpId)
        if(!item.isLast){
          ipdomStack.push(warpId, IPDOMItem(nextPC =  pc + cp.instrByte,
            nextThreadMask = item.nextThreadMask.lazyZip(oldThreadMasks).map(_ || _) , isLast = true))
        }
        sch.warpPCs(warpId).update(item.nextPC)
        sch.activeThreads(warpId).lazyZip(item.nextThreadMask).foreach(_.update(_))
      }
    }
  }

  case class BAR() extends  VortexInstr with WarpIndependentInstructionModel with WarpCtrlInstr {
    val RS1 = registerOperand(Yavg.RS1,  MultiRange(15 to 19))
    val RS2 = registerOperand(Yavg.RS2,  MultiRange(20 to 24))
    val uop = SingleDecoding(M"0000000----------011000000001011")
    override def warpSim(warpId: Int)(implicit ctx: Context): Unit = {
      val sch = ctx.host[SchedulePlugin]
      val reg = ctx.host[RegFileService]
      val cp = ctx.host[YavgCoreParam]
      val bar = ctx.host[BarrierPlugin]

      val tmasks = sch.activeThreads(warpId)
      val lastActiveThreadIndex = getLastActiveThreadIndex(tmasks.map(_.get))
      val barrierId = reg.read(warpId)(lastActiveThreadIndex)(RS1.addr).toInt
      val size = reg.read(warpId)(lastActiveThreadIndex)(RS2.addr).toInt
      for(i <- 0 until cp.threadNumPerWarp if tmasks(i).get){
        assert(barrierId == reg.read(warpId)(i)(RS1.addr), "barrier id divaricated")
        assert(size == reg.read(warpId)(i)(RS2.addr), "barrier size divaricated")
      }
      assert(size <= cp.warpNum, "barrier size overflow")
      assert(size > 0, "barrier size must > 0")
      bar.arrive(barrierId, size)
      breakable{
        while(true){
          if(bar.isReady(barrierId)){
            bar.depart(barrierId)
            // wait for all warps to leave bar
            while(bar.isReady(barrierId)){
              sch.`yield`()
            }
            break()
          } else {
            sch.`yield`()
          }
        }
      }
    }
  }
  val PRED_NEG = ImmOperand(1)
  case class PRED() extends VortexInstr with WarpIndependentInstructionModel with WarpCtrlInstr {
    val RS1 = registerOperand(Yavg.RS1, MultiRange(15 to 19))
    val RS2 = registerOperand(Yavg.RS2, MultiRange(20 to 24))
    val NEG = registerOperand(PRED_NEG, MultiRange(25 to 25))
    val uop = SingleDecoding(M"000000-----------010000000001011")

    override def warpSim(warpId: Int)(implicit ctx: Context): Unit = {
      val sch = ctx.host[SchedulePlugin]
      val reg = ctx.host[RegFileService]
      val cp = ctx.host[YavgCoreParam]

      val oldThreadMasks = sch.activeThreads(warpId).map(_.get)
      val lastActiveThreadIndex = getLastActiveThreadIndex(oldThreadMasks)
      val maskBitMask = (BigInt(1) << cp.threadNumPerWarp) - 1
      val fallbackTMask = reg.read(warpId)(lastActiveThreadIndex)(RS2.addr) & maskBitMask
      val isNeg = (NEG.value & 1) == 1

      for (i <- 0 until cp.threadNumPerWarp if oldThreadMasks(i)) {
        assert((reg.read(warpId)(i)(RS2.addr) & maskBitMask) == fallbackTMask, "pred fallback tmask divaricated")
      }
      assert(fallbackTMask != 0, "pred fallback tmask must be non-zero")

      val nextThreadMasks = for (i <- 0 until cp.threadNumPerWarp) yield {
        val rawCond = (reg.read(warpId)(i)(RS1.addr) & 1) == 1
        val predCond = if (isNeg) !rawCond else rawCond
        oldThreadMasks(i) && predCond
      }

      val fallbackThreadMasks = (0 until cp.threadNumPerWarp).map(i => ((fallbackTMask >> i) & 1) == 1)
      val targetThreadMasks = if (nextThreadMasks.exists(identity)) nextThreadMasks else fallbackThreadMasks
      sch.activeThreads(warpId).lazyZip(targetThreadMasks).foreach(_.update(_))
    }
  }
}
