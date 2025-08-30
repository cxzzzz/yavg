package yavg.test.core

import scribe.{Level, Logger}
import yavg.GlobalParam
import yavg.isa.Vortex.{ADD, ADDI, ANDI, JAL, JALR, JOIN, LW, ORI, SLTIU, SPLIT, SW, TMC, WSPAWN, WarpCtrlInstr, XORI}
import yavg.isa.{Instruction, VortexSimContext}
import yavg.rtl.core.VortexCore
import yavg.rtl.core.execute.ExecutePlugin
import yavg.sim.{CoreSimulator, WarpSimulator}
import yavg.test.lib.InstrRandomizer
import org.scalacheck.Gen




class VortexCoreSingleInstrTestBench(coreGen: =>VortexCore, golden: CoreSimulator[VortexSimContext]) extends VortexCoreTestbenchBase(coreGen, golden) {

  val instrs = compiledCore.dut.host.list[ExecutePlugin].flatMap(_.getSupportedInstructions)
  val gp = golden.gp

  def genTestInstrs(instr:Instruction): Map[Long, Seq[Instruction]] = {
    instr match {
      case instr: WarpCtrlInstr => instr match {
        case instr: WSPAWN => Map( 0L -> (InstrRandomizer.sample(ADDI()).RS1(0).RD(1) :: ADDI().RS1(0).RD(2).IMM(12<<1) ::
          WSPAWN().RS1(1).RS2(2) :: InstrRandomizer.sample(ORI()) :: Nil))
        case instr: TMC => Map( 0L -> (InstrRandomizer.sample(ADDI()).RS1(0).RD(1) +: ADDI().RS1(0).RD(2).IMM(12<<1) +:
          WSPAWN().RS1(1).RS2(2) +: genRegInitInstrs() :+ InstrRandomizer.sample(TMC()) :+ InstrRandomizer.sample(ORI())))
        //TODO: direct case
        case _: SPLIT | _: JOIN => {
          Map( 0L ->
            (ORI().RS1(0).IMM((1L << gp.threadNumPerWarp)-1).RD(1) :: TMC().RS1(1) :: InstrRandomizer.sample(ORI()).RD(3) ::
              InstrRandomizer.sample(SPLIT()).RS1(3).RD(4) :: JAL().RD(0).IMM(3*2) ::
              XORI().RS1(0).RD(10).IMM(100) :: JAL().RD(0).IMM(2*2) ::
              ORI().RS1(0).RD(10).IMM(200) ::
              JOIN().RS1(4) :: Nil))
        }
      }
      case instr: JAL => {
        val jImm = Gen.choose(0 , (1 << 19) - 1).retryUntil(_ % 2 == 0).sample.get // TODO: only support imm > 0
        val jalInstrs: Seq[Instruction] =
          (InstrRandomizer.sample(ADDI()).RS1(0).RD(1) :: ADDI().RS1(0).RD(2).IMM(12<<1) :: WSPAWN().RS1(1).RS2(2) :: Nil) ++ genRegInitInstrs() ++ (InstrRandomizer.sample(TMC()) :: InstrRandomizer.sample(JAL()).IMM(jImm) :: Nil)

        Map(0L -> jalInstrs,
          (jalInstrs.length *4 - 4 + jImm*2).toLong -> (InstrRandomizer.sample(ORI())::Nil),
        )
      }
      case instr: JALR => {
        val jImm = Gen.choose(0 , (1 << 12) - 1).retryUntil(_ % 4 == 0).sample.get // TODO: only support imm > 0
        //val jRS = Gen.choose(0, (1 << 12) - 1).retryUntil(_ % 4 == 0).sample.get
        val jalInstrs: Seq[Instruction] =
          (InstrRandomizer.sample(ADDI()).RS1(0).RD(1) :: ADDI().RS1(0).RD(2).IMM(12<<1) :: WSPAWN().RS1(1).RS2(2) :: Nil) ++ genRegInitInstrs() ++ (InstrRandomizer.sample(TMC()) :: InstrRandomizer.sample(JALR()).RS1(0).IMM(jImm) :: Nil)
        Map(0L -> jalInstrs,
          (jImm).toLong -> (InstrRandomizer.sample(ORI())::Nil),
        )
      }
      case instr: LW => {
        val rs1Addr = Gen.choose(0, 31).sample.get
        val rs1Value = Gen.choose(0, (1<<12)-1).retryUntil(_ % 4 == 0).sample.get
        val immValue = Gen.choose(0, (1<<12)-1).retryUntil(_ % 4 == 0).sample.get
        Map(0L -> (genWarpInitInstrs() ++ genRegInitInstrs() ++ Seq(ADDI().RD(rs1Addr).RS1(0).IMM(rs1Value), InstrRandomizer.sample(instr).RS1(rs1Addr).IMM(immValue))))
      }
      case instr: SW => {
        val rs1Addr = Gen.choose(0, 31).sample.get
        val rs1Value = Gen.choose(0, (1<<12)-1).retryUntil(_ % 4 == 0).sample.get
        val immValue = Gen.choose(0, (1<<12)-1).retryUntil(_ % 4 == 0).sample.get
        Map(0L -> (genWarpInitInstrs() ++ genRegInitInstrs() ++ Seq(ADDI().RD(rs1Addr).RS1(0).IMM(rs1Value), InstrRandomizer.sample(SW()).RS1(rs1Addr).IMM(immValue),
          InstrRandomizer.sample(LW()).RS1(rs1Addr).IMM(immValue))))
      }
      case instr => Map(0L -> (genWarpInitInstrs() ++ genRegInitInstrs() ++ Seq(InstrRandomizer.sample(instr))))
    }
  }

  def genRegInitInstrs(): Seq[Instruction] = {
    val initInstrs = for(i <- 1 until gp.gpRegisterNum) yield {
      Seq(ADD().RS1(0).RS2(0).RD(i), InstrRandomizer.sample(ORI()).RS1(i).RD(i))
    }
    initInstrs.flatten
  }
  def genWarpInitInstrs(): Seq[Instruction] = {
    Seq(
      ORI().RS1(0).RD(1).IMM(Gen.choose(1, (1 << 12)-1).retryUntil( _ % (BigInt(1) << gp.threadNumPerWarp) != 0).sample.get),
      TMC().RS1(1),
    )
  }

  def run(timeout:Long, instrs: Seq[Instruction] = Nil) = {
    val instrTypes = instrs.map(_.getClass)
    val testInstrs = if (instrs.isEmpty) this.instrs else this.instrs.filter(instr => instrTypes.contains(instr.getClass))
    for(instr <- testInstrs){
      iCache.reset()
      iCache.setDefaultInstr(TMC().RS1(0))

      val testSeq = genTestInstrs(instr)
      if(testSeq.nonEmpty){
        for( (addr, instrs) <- testSeq) {
          iCache.addInstrs(instrs, startAddr = addr)
        }
        scribe.info(s"test instr: ${instr}")
        doSim(timeout, name = instr.getClass.getSimpleName)
      } else {
        scribe.warn(s"skip test instr: ${instr}")
      }
    }
  }
}

object VortexCoreSingleInstrTestBench extends App {
  val gp = GlobalParam()
  scribe.Logger.root.withMinimumLevel(Level.Trace).replace()
  val tb = new VortexCoreSingleInstrTestBench(new VortexCore(gp), new CoreSimulator[VortexSimContext](gp, new VortexSimContext(gp), (warpId, context) => new WarpSimulator[VortexSimContext](warpId, context)))
  tb.run(10000)
  //tb.run(10000, instrs = JAL() :: Nil)
  //tb.run(10000, instrs = WSPAWN() :: Nil)
}