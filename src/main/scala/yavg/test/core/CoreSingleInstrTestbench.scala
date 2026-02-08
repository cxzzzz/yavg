package yavg.test.core

import scribe.{Level, Logger}
import yavg.YavgCoreParam
import yavg.isa.Yavg._
import yavg.isa.{Instruction, YavgCoreContext}
import yavg.rtl.core.YavgCore
import yavg.rtl.core.execute.ExecutePlugin
import yavg.sim.{CoreSimulator, WarpSimulator}
import yavg.test.lib.InstrRandomizer
import org.scalacheck.Gen
import scribe.file.FileWriter
import yavg.rtl.core.issue.scoreboard.{BitmapWarpScoreboardPlugin, EntryBasedWarpScoreboardPlugin}
import yavg.rtl.core.issue.{IssuePlugin, IssueService}

import scala.::

class CoreSingleInstrTestbench(hwGen: =>YavgCore, sim: CoreSimulator) extends CoreTestbench(hwGen, sim) {

  val supportedInstrs = compiledHw.dut.host.list[ExecutePlugin].flatMap(_.getSupportedInstructions)


  def genTestInstrs(instr:Instruction): Map[Long, Seq[Instruction]] = {
    val activeWarpNum = Gen.choose(1, cp.warpNum).sample.get
    instr match {
      case instr: WarpCtrlInstr => {instr match {
        case instr: WSPAWN => Map( 0L -> (ADDI().RS1(0).RD(1).IMM(activeWarpNum) :: ADDI().RS1(0).RD(2).IMM(12) ::
          WSPAWN().RS1(1).RS2(2) :: InstrRandomizer.sample(ORI()) :: Nil))
        case instr: TMC => Map( 0L -> (ADDI().RS1(0).RD(1).IMM(activeWarpNum)  +: ADDI().RS1(0).RD(2).IMM(12) +:
          WSPAWN().RS1(1).RS2(2) +: genRegInitInstrs() :+ InstrRandomizer.sample(TMC()) :+ InstrRandomizer.sample(ORI())))
        //TODO: direct case
        case _: SPLIT | _: JOIN => {
          Map( 0L ->
            (ORI().RS1(0).IMM((1L << cp.threadNumPerWarp)-1).RD(1) ::
              TMC().RS1(1) ::
              CSRRS().RS1(0).IMM(0xCC0).RD(10)::    // thread id
              InstrRandomizer.sample(ORI()).RD(3)::
              AND().RS1(3).RS2(10).RD(3)::
              InstrRandomizer.sample(ORI()).RD(3):: // random cond value
              ADDI().RD(4).RS1(0).IMM(10*4)::
              SPLIT().RS1(3).RS2(4).RD(11) ::
              XORI().RS1(0).RD(10).IMM(100) ::
              JAL().RD(0).IMM(2*2) ::
              ORI().RS1(0).RD(10).IMM(200) ::
              JOIN().RS1(11) :: Nil))
        }
        case _: BAR => {
          val barrierId = Gen.choose(0, cp.warpNum/2 - 1).sample.get
          val warpNumPerBarrier = Gen.choose(2, cp.warpNum).sample.get
          //val barrierGroupNum = Gen.choose(1, cp.warpNum/warpNumPerBarrier).sample.get
          val barrierGroupNum = 1
          val activeWarpNum = warpNumPerBarrier * barrierGroupNum
          Map(
            0L -> (ADDI().RS1(0).RD(1).IMM(activeWarpNum) :: ADDI().RS1(0).RD(2).IMM(12) ::
              WSPAWN().RS1(1).RS2(2) :: ADDI().RS1(0).RD(5).IMM(barrierId) :: ADDI().RS1(0).RD(6).IMM(warpNumPerBarrier) :: BAR().RS1(5).RS2(6) :: InstrRandomizer.sample(ORI()) :: Nil))
        }
      }}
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
        val activeWarpNum = Gen.choose(1, cp.warpNum).sample.get
        val jalInstrs: Seq[Instruction] =
          (ADDI().IMM(activeWarpNum).RS1(0).RD(1) :: ADDI().RS1(0).RD(2).IMM(12) :: WSPAWN().RS1(1).RS2(2) :: Nil) ++ genRegInitInstrs() ++ (InstrRandomizer.sample(TMC()) :: jInstr :: Nil)

        Map(0L -> jalInstrs,
          (jalInstrs.length *4 - 4 + jImm*2).toLong -> (InstrRandomizer.sample(ORI())::Nil),
        )
      }
      case _: DIV => {
        Map(0L -> (genWarpInitInstrs() ++ genRegInitInstrs() ++ Seq(
          ADDI().RD(1).RS1(0).IMM(123),
          ADDI().RD(2).RS1(0).IMM(7),
          DIV().RS1(1).RS2(2).RD(3)
        )))
      }
      case _: REM => {
        Map(0L -> (genWarpInitInstrs() ++ genRegInitInstrs() ++ Seq(
          ADDI().RD(1).RS1(0).IMM(123),
          ADDI().RD(2).RS1(0).IMM(7),
          REM().RS1(1).RS2(2).RD(3)
        )))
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

        val threadIdRegAddr = Gen.choose(0, 31).retryUntil(_ != rs1Addr).sample.get
        val threadIdMultImm = Gen.choose(0, 5).sample.get * byteSize
        val threadIdMultRegAddr = Gen.choose(0, 31).retryUntil(r => r != rs1Addr && r != threadIdRegAddr).sample.get

        Map(0L -> (genWarpInitInstrs() ++ genRegInitInstrs()
          ++ genGetThreadIdInstrs(threadIdRegAddr) ++ Seq(ADDI().RS1(0).IMM(threadIdMultImm).RD(threadIdMultRegAddr), MUL().RS1(threadIdRegAddr).RS2(threadIdMultRegAddr).RD(rs1Addr))
          ++ Seq(ADDI().RD(rs1Addr).RS1(0).IMM(rs1Value),
          InstrRandomizer.sample(instr).RS1(rs1Addr).IMM(immValue))))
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
    val initInstrs = for(i <- 1 until cp.gpRegisterNum) yield {
      Seq(ADD().RS1(0).RS2(0).RD(i), InstrRandomizer.sample(ORI()).RS1(i).RD(i))
    }
    initInstrs.flatten
  }
  def genWarpInitInstrs(): Seq[Instruction] = {
    Seq(
      ORI().RS1(0).RD(1).IMM(Gen.choose(1, (1 << 12)-1).retryUntil( _ % (BigInt(1) << cp.threadNumPerWarp) != 0).sample.get),
      TMC().RS1(1),
    )
  }

  def genGetThreadIdInstrs(dstReg:Int): Seq[Instruction] = {
    Seq(
      CSRRS().RS1(0).IMM(0xF14).RD(dstReg),
    )
  }

  def run(timeout:Long, instrs: Seq[Instruction] = Nil) = {
    val instrTypes = instrs.map(_.getClass)
    val testInstrs = if (instrs.isEmpty) this.supportedInstrs else this.supportedInstrs.filter(instr => instrTypes.contains(instr.getClass))
    for(instr <- testInstrs){
      val testSeq = genTestInstrs(instr)
      this.withInstrs(testSeq, TMC().RS1(0) )
      if(testSeq.nonEmpty){
        scribe.info(s"test instr: ${instr}")
        scribe.info(s"test seq: ${testSeq}")
        doSim(timeout, name = instr.getClass.getSimpleName)
      } else {
        scribe.warn(s"skip test instr: ${instr}")
      }
    }
  }
}

object CoreSingleInstrTestbench extends App {
  val cp = YavgCoreParam()
  scribe.Logger.root.withMinimumLevel(Level.Info).withHandler(writer=new FileWriter("log.txt")).replace()
  val tb = new CoreSingleInstrTestbench(YavgCore.default(cp).replacePlugin[IssueService](new IssuePlugin(cp, new EntryBasedWarpScoreboardPlugin(cp, 8))),
    new CoreSimulator(new YavgCoreContext(cp)))
  //for(i <- 0 until 20) {
  //  tb.run(1_000_000, instrs = SPLIT() :: Nil)
  //}
  for(i <- 0 until 5) {
    tb.run(8_000_000)
  }
}
