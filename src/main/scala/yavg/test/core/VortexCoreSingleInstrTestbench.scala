package yavg.test.core

import scribe.{Level, Logger}
import yavg.GlobalParam
import yavg.isa.Vortex._
import yavg.isa.{Instruction, VortexSimContext}
import yavg.rtl.core.VortexCore
import yavg.rtl.core.execute.ExecutePlugin
import yavg.sim.{CoreSimulator, WarpSimulator}
import yavg.test.lib.InstrRandomizer
import org.scalacheck.Gen




class VortexCoreSingleInstrTestBench(coreGen: =>VortexCore, golden: CoreSimulator[VortexSimContext]) extends VortexCoreTestbenchBase(coreGen, golden) {

  val supportedInstrs = compiledCore.dut.host.list[ExecutePlugin].flatMap(_.getSupportedInstructions)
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
      case instr: BType => Map(0L -> (genWarpInitInstrs() ++ genRegInitInstrs() ++ Seq(InstrRandomizer.sample(instr).IMM(8), InstrRandomizer.sample(ORI()))))
      case _: JAL | _: JALR  => {
        val jImm = instr match {
          case instr: JAL => Gen.choose(1024, (1 << 19) - 1).retryUntil(_ % 2 == 0).sample.get // TODO: only support imm > instr num * 4, to avoid dead loop
          case instr: JALR => Gen.choose(1024 , (1 << 12) - 1).retryUntil(_ % 4 == 0).sample.get // TODO: only support imm > instr num * 4, to avoid dead loop
        }
        val jInstr = instr match {
          case instr: JAL => InstrRandomizer.sample(JAL()).IMM(jImm)
          case instr: JALR => InstrRandomizer.sample(JALR()).RS1(0).IMM(jImm)
        }
        val activeWarpNum = Gen.choose(1, gp.warpNum).sample.get
        val jalInstrs: Seq[Instruction] =
          (ADDI().IMM(activeWarpNum).RS1(0).RD(1) :: ADDI().RS1(0).RD(2).IMM(12<<1) :: WSPAWN().RS1(1).RS2(2) :: Nil) ++ genRegInitInstrs() ++ (InstrRandomizer.sample(TMC()) :: jInstr :: Nil)

        Map(0L -> jalInstrs,
          (jalInstrs.length *4 - 4 + jImm*2).toLong -> (InstrRandomizer.sample(ORI())::Nil),
        )
      }
      case instr: Load => {
        val byteSize = instr match {
          case _: LW => 4
          case _: LH | _: LHU => 2
          case _: LB | _: LBU => 1
        }
        val rs1Addr = Gen.choose(0, 31).sample.get
        val rs1Value = Gen.choose(0, (1<<12)-1).retryUntil(_ % byteSize == 0).sample.get
        val immValue = Gen.choose(0, (1<<12)-1).retryUntil(_ % byteSize == 0).sample.get
        Map(0L -> (genWarpInitInstrs() ++ genRegInitInstrs() ++ Seq(ADDI().RD(rs1Addr).RS1(0).IMM(rs1Value), InstrRandomizer.sample(instr).RS1(rs1Addr).IMM(immValue))))
      }
      case instr: Store => {
        val byteSize = instr match {
          case _: SW => 4
          case _: SH => 2
          case _: SB => 1
        }
        val loadInstr = instr match {
          case _: SW => LW()
          case _: SH => LH()
          case _: SB => LB()
        }
        val rs1Addr = Gen.choose(0, 31).sample.get
        val rs1Value = Gen.choose(0, (1<<12)-1).retryUntil(_ % byteSize == 0).sample.get
        val immValue = Gen.choose(0, (1<<12)-1).retryUntil(_ % byteSize == 0).sample.get
        Map(0L -> (genWarpInitInstrs() ++ genRegInitInstrs() ++ Seq(ADDI().RD(rs1Addr).RS1(0).IMM(rs1Value), InstrRandomizer.sample(instr).RS1(rs1Addr).IMM(immValue),
          InstrRandomizer.sample(loadInstr).RS1(rs1Addr).IMM(immValue))))
      }
      case _: CSRRC | _: CSRRS => {
        val csrAddr = Gen.oneOf(Seq(0xCC0, 0xCC1, 0xF14)).sample.get
        val ninstr = instr match {
          case instr: CSRRC => InstrRandomizer.sample(CSRRC()).IMM(csrAddr).RS1(0)
          case instr: CSRRS => InstrRandomizer.sample(CSRRS()).IMM(csrAddr).RS1(0)
        }
        Map(0L -> (genWarpInitInstrs() ++ genRegInitInstrs() :+ ninstr))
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
    val testInstrs = if (instrs.isEmpty) this.supportedInstrs else this.supportedInstrs.filter(instr => instrTypes.contains(instr.getClass))
    for(instr <- testInstrs){
      golden.reset()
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
  //tb.run(50000)
  for(i <- 0 until 5) {
    tb.run(50000)
  }
  //tb.run(10000, instrs = WSPAWN() :: Nil)
}