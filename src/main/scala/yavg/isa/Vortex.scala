package yavg.isa

import spinal.core.{AreaRoot, LiteralBuilder, log2Up}
import yavg.GlobalParam
import yavg.emu.ICacheEmu
import yavg.rtl.lib.MultiRange
import yavg.emu.core.{RegFileEmu, ScheduleEmu}
import yavg.sim.{BasicSimContext, SimContext}

import collection.{immutable, mutable}


trait VortexSimContext extends BasicSimContext {
  val gp: GlobalParam
  val regfile: RegFileEmu
}

class VortexSimContextImpl(val gp:GlobalParam) extends VortexSimContext {
  val regfile = new RegFileEmu(gp.warpNum, gp.threadNumPerWarp, gp.gpRegisterNum, 32)
  val schedule = new ScheduleEmu(gp)
  val iCache = new ICacheEmu(32)
}

object Vortex extends AreaRoot{
  val RS1 = RegSrcOperand(dataWidth = 32, addrWidth = 5)
  val RS2 = RegSrcOperand(dataWidth = 32, addrWidth = 5)
  val IMM = ImmOperand(dataWidth = 12)
  val RD = RegDstOperand(dataWidth = 32, addrWidth = 5)

  protected abstract class VortexInstr extends Instruction {
    override def encode(): BigInt = uop.key.value | operands.map(_.encode).reduce(_ | _)
  }

  def signed(value: BigInt, width:Int = 32): BigInt = {
    val sign: Boolean = ((value >> (width - 1)) & 1) == 1
    if (sign) {value - (BigInt(1) << width)} else value
  }

  def mask(value: BigInt , width:Int): BigInt = value & (1 << width) - 1

  abstract class RType extends VortexInstr with ThreadIndependentInstructionModel[VortexSimContext] {
    val RS1 = registerOperand(Vortex.RS1, MultiRange(15 to 19))
    val RS2 = registerOperand(Vortex.RS2,  MultiRange(20 to 24))
    val RD = registerOperand(Vortex.RD, MultiRange(7 to 11))

    def simOp(rs1: BigInt, rs2: BigInt): BigInt
    override def threadSim(warpId:Int, threadId: Int)(implicit ctx: VortexSimContext): Unit = {
      val rs1Value = ctx.regfile.read(warpId)(threadId)(RS1.addr)
      val rs2Value = ctx.regfile.read(warpId)(threadId)(RS2.addr)
      val rdValue = simOp(rs1Value, rs2Value)
      ctx.regfile.write(warpId)(threadId)(RD.addr, rdValue)
    }
  }

  abstract class IType extends VortexInstr with ThreadIndependentInstructionModel[VortexSimContext] {
    val RS1 = registerOperand(Vortex.RS1,  MultiRange(15 to 19))
    val RD = registerOperand(Vortex.RD, MultiRange(7 to 11))
    val IMM = registerOperand(Vortex.IMM, MultiRange(20 to 31))

    def simOp(rs1: BigInt, imm: BigInt): BigInt
    override def threadSim(warpId:Int, threadId: Int)(implicit ctx: VortexSimContext): Unit = {
      val rs1Value = ctx.regfile.read(warpId)(threadId)(RS1.addr)
      val immValue = IMM.value
      val rdValue = simOp(rs1Value, immValue)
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
    override def simOp(rs1: BigInt, imm: BigInt): BigInt = { if(rs1 < signed(imm, width=12)) 1 else 0 }
  }

  case class XORI() extends IType {
    val uop = SingleDecoding(M"-----------------100-----0010011")
    override def simOp(rs1: BigInt, imm: BigInt): BigInt = rs1 ^ signed(imm, width=12)
  }

  case class ORI() extends IType {
    val uop = SingleDecoding(M"-----------------110-----0010011")
    override def simOp(rs1: BigInt, imm: BigInt): BigInt = rs1 | signed(imm, width=12)
  }

  case class ANDI() extends IType {
    val uop = SingleDecoding(M"-----------------111-----0010011")
    override def simOp(rs1: BigInt, imm: BigInt): BigInt = rs1 & signed(imm, width=12)
  }

  case class SLLI() extends IType {
    val uop = SingleDecoding(M"0000000----------001-----0010011")
    override def simOp(rs1: BigInt, imm: BigInt): BigInt = rs1 << ((imm & 0x1F).toInt)
  }

  case class SRLI() extends IType {
    val uop = SingleDecoding(M"0000000----------101-----0010011")
    override def simOp(rs1: BigInt, imm: BigInt): BigInt = rs1 >> ((imm & 0x1F).toInt)
  }

  case class SRAI() extends IType {
    val uop = SingleDecoding(M"0100000----------101-----0010011")
    override def simOp(rs1: BigInt, imm: BigInt): BigInt = signed(rs1) >> ((imm & 0x1F).toInt)
  }


  case class TMC() extends VortexInstr with WarpIndependentInstructionModel[VortexSimContext] {
    val RS1 = registerOperand(Vortex.RS1,  MultiRange(15 to 19))
    val uop = SingleDecoding(M"0001000----------000-----0000000") //TODO: TMC uop
    override def warpSim(warpId: Int)(implicit ctx: VortexSimContext): Unit = {
      val schedule = ctx.schedule
      val oldTMasks = schedule.activeThreads(warpId)
      val lastActiveThreadIndex = oldTMasks.lastIndexWhere(_.get) max 0

      val newTmasks = ctx.regfile.read(warpId)(lastActiveThreadIndex)(RS1.addr)
      for(i <- 0 until ctx.schedule.activeThreads(warpId).length){
        val newTMask = ((newTmasks >> i) & 1) == 1
        schedule.activeThreads(warpId)(i).update(newTMask)
      }
      if(newTmasks == 0) schedule.activeWarps(warpId).update(false)
    }
  }

  case class WSPAWN() extends VortexInstr with WarpIndependentInstructionModel[VortexSimContext] {
    val RS1 = registerOperand(Vortex.RS1,  MultiRange(15 to 19))
    val RS2 = registerOperand(Vortex.RS2,  MultiRange(20 to 24))
    val uop = SingleDecoding(M"0001000----------000-----0000001")
    override def warpSim(warpId: Int)(implicit ctx: VortexSimContext): Unit = {
      val schedule = ctx.schedule
      val oldTMasks = schedule.activeThreads(warpId)
      val lastActiveThreadIndex = oldTMasks.lastIndexWhere(_.get) max 0

      val newActiveWarpNum = mask(ctx.regfile.read(warpId)(lastActiveThreadIndex)(RS1.addr) , width = log2Up(ctx.gp.warpNum)).toInt
      val newPC = mask(ctx.regfile.read(warpId)(lastActiveThreadIndex)(RS2.addr) >> 1 , width = ctx.gp.pcWidth).toLong

      while(true) {
        val oldWarps = schedule.activeWarps.map(a => if(a.get) 1 else 0).sum
        if(oldWarps == 1){
          for(i <- (0 until ctx.gp.warpNum) if i != warpId){
            if(i < newActiveWarpNum) {
              schedule.activeWarps(i).update(i < newActiveWarpNum)
              schedule.warpPCs(i).update(newPC)
            } else {
              schedule.activeWarps(i).update(false)
            }
          }
        }else{
          Thread.`yield`()
        }
      }
    }
  }

}

