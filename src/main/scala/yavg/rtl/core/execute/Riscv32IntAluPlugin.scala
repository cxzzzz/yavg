package yavg.rtl.core.execute

import spinal.core._
import spinal.lib.misc.pipeline._
import yavg.GlobalParam
import yavg.isa.Riscv32
import yavg.isa.Riscv32.{RD, RS1, RS2}
import yavg.rtl.core.issue.{IssuePlugin, IssueService}
import yavg.rtl.core.issue.regfile.WriteBackPayload
import yavg.rtl.core.schedule.ScheduleService


class Riscv32IntAluPlugin(gp:GlobalParam) extends ExecutePlugin {

  def headNodes() = Seq(logic.inNode)
  def tailNodes() = Seq[Node]()

  object OPType extends SpinalEnum{
    val NONE, ADD,SUB,SLT, XOR,OR,AND = newElement()
  }


  val pre = during setup new Area{
    val intOp = Payload(OPType())

    decodeDefault(intOp -> OPType.NONE)
    add(Riscv32.ADD()).decode(intOp -> OPType.ADD)
    add(Riscv32.SUB()).decode(intOp -> OPType.SUB)
    add(Riscv32.SLT()).decode(intOp -> OPType.SLT)
    add(Riscv32.XOR()).decode(intOp -> OPType.XOR)
    add(Riscv32.OR()).decode(intOp -> OPType.OR)
    add(Riscv32.AND()).decode(intOp -> OPType.AND)

    val wbNode = host[IssueService].addWriteBackNode(0)
    val rwNode = host[ScheduleService].addResumeWarpNode()
    setup()
  }

  val logic = during build new Area{

    val inNode, opNode = new Node()
    val wbNode = pre.wbNode
    val rwNode = pre.rwNode

    inNode >> FK(synchronous = false)>> Seq(opNode, rwNode)
    opNode >-> wbNode

    val op = new opNode.Area{
      for(i <- 0 until gp.threadNumPerWarp){
        switch(this(pre.intOp)){
          is(OPType.ADD){
            this(RD.value, i) := (this(RS1.value, i).asSInt + this(RS2.value, i).asSInt).asBits.resized
          }
          is(OPType.SUB){
            this(RD.value, i) := (this(RS1.value, i).asSInt - this(RS2.value, i).asSInt).asBits.resized
          }
          is(OPType.SLT){
            this(RD.value, i) := (this(RS1.value, i).asSInt < this(RS2.value, i).asSInt).asBits.resized
          }
          is(OPType.XOR){
            this(RD.value, i) := this(RS1.value, i) ^ this(RS2.value, i)
          }
          is(OPType.OR){
            this(RD.value, i) := this(RS1.value, i) | this(RS2.value, i)
          }
          is(OPType.AND){
            this(RD.value, i) := this(RS1.value, i) & this(RS2.value, i)
          }
          default{
            this(RD.value, i).assignDontCare()
          }
        }
      }
    }


    val wbArea = new wbNode.Area{
      wbNode.addr := RD.addr
      wbNode.mask := gp.threadMask
      wbNode.strb.setAll()
      this(wbNode.value) := Vec((0 until gp.threadNumPerWarp).map(this(RD.value, _)))
    }

    val rwArea = new rwNode.Area{
      rwNode.resumeWarp := True
    }
  }
}
