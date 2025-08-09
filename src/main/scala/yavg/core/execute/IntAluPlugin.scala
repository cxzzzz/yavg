package yavg.core.execute

import spinal.core._
import spinal.lib.misc.pipeline._
import yavg.GlobalParam
import yavg.core.issue.regfile.WriteBackIf
import yavg.core.issue.{IssuePlugin, IssueService}
import yavg.isa.Riscv32
import yavg.isa.Riscv32.{RD, RS1, RS2}

class IntAluPlugin(gp:GlobalParam) extends ExecutePlugin {

  object OPType extends SpinalEnum{
    val NONE, ADD,SUB,SLT,XOR,OR,AND = newElement()
  }

  val INT_OP = Payload(OPType())
  decodeDefault(INT_OP -> OPType.NONE)

  add(Riscv32.ADD()).decode(INT_OP -> OPType.ADD)
  add(Riscv32.SUB()).decode(INT_OP -> OPType.SUB)
  add(Riscv32.SLT()).decode(INT_OP -> OPType.SLT)
  add(Riscv32.XOR()).decode(INT_OP -> OPType.XOR)
  add(Riscv32.OR()).decode(INT_OP -> OPType.OR)
  add(Riscv32.AND()).decode(INT_OP -> OPType.AND)

  def getLinks(): Seq[Link] = Seq(logic.opLink, logic.outLink)
  def getInNodes() = Seq(logic.inNode)
  def getOutNodes() = Seq[Node]()


  val pre = during setup new Area{
    val issue = host[IssueService]
    val writeBackIf = issue.addWriteBackIf(0)
  }

  val logic = during build new Area{

    val inNode, opNode, outNode = new Node()
    val opLink = new DirectLink(inNode, opNode)
    val outLink = new StageLink(opNode, outNode)

    val op = new opNode.Area{
      for(i <- 0 until gp.threadNumPerWarp){
        switch(this(INT_OP)){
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

    val writeBackIf = pre.writeBackIf
    val out = new outNode.Area{
      writeBackIf.translateFrom(this.toStream( node => {
        val wb = cloneOf(writeBackIf.payload)
        wb.addr := node(RD.addr)
        wb.mask := node(gp.TMASK)
        wb.strb.setAll()
        wb
      }))(_ := _)
    }
  }
}
