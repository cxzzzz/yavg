package yavg.core.execute

import spinal.core._
import spinal.lib.misc.pipeline._
import yavg.GlobalParam
import yavg.core.issue.regfile.WriteBackPayload
import yavg.core.issue.{IssuePlugin, IssueService}
import yavg.isa.Riscv32
import yavg.isa.Riscv32.{RD, RS1, RS2}

class IntAluPlugin(gp:GlobalParam) extends ExecutePlugin {

  object OPType extends SpinalEnum{
    val NONE, ADD,SUB,SLT,XOR,OR,AND = newElement()
  }

  val intOp = Payload(OPType())
  decodeDefault(intOp -> OPType.NONE)

  add(Riscv32.ADD()).decode(intOp -> OPType.ADD)
  add(Riscv32.SUB()).decode(intOp -> OPType.SUB)
  add(Riscv32.SLT()).decode(intOp -> OPType.SLT)
  add(Riscv32.XOR()).decode(intOp -> OPType.XOR)
  add(Riscv32.OR()).decode(intOp -> OPType.OR)
  add(Riscv32.AND()).decode(intOp -> OPType.AND)

  def getLinks(): Seq[Link] = Seq(logic.opLink, logic.outLink)
  def getInNodes() = Seq(logic.inNode)
  def getOutNodes() = Seq[Node]()


  val pre = during setup new Area{
    val issue = host[IssueService]
    val wbNode  = issue.addWriteBackNode(0)
  }

  val logic = during build new Area{

    val inNode, opNode, outNode = new Node()
    val opLink = new DirectLink(inNode, opNode)
    val outLink = new StageLink(opNode, outNode)

    val op = new opNode.Area{
      for(i <- 0 until gp.threadNumPerWarp){
        switch(this(intOp)){
          is(OPType.ADD){
            this(RD.value, i) := (this(RS1.value, i).asSInt + this(RS2.value, i).asSInt).asBits
          }
          is(OPType.SUB){
            this(RD.value, i) := (this(RS1.value, i).asSInt - this(RS2.value, i).asSInt).asBits
          }
          is(OPType.SLT){
            this(RD.value, i) := (this(RS1.value, i).asSInt < this(RS2.value, i).asSInt).asBits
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
        }
      }
    }

    val wbNode = pre.wbNode
    val wbLink = new DirectLink(opNode, wbNode)

    val wbArea = new wbNode.Area{
      wbNode.addr := RD.addr
      wbNode.mask := gp.threadMask
      wbNode.strb.setAll()
      wbNode.value.setAll()
    }
  }
}
