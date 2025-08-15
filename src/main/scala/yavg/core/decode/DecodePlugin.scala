package yavg.core.decode

import spinal.core._
import spinal.lib.logic.Masked
import spinal.lib.misc.pipeline.{CtrlLink, DirectLink, Link, Node, Payload, StageLink}
import spinal.lib.misc.plugin.FiberPlugin
import yavg.GlobalParam
import yavg.isa.MicroOp
import yavg.lib.MultiRange
import yavg.lib.MultiRange.BitMultiRangeExt
import yavg.misc.PipelineService
import scala.collection.mutable
import yavg.lib.DecodingSpec

class DecodePlugin(gp: GlobalParam) extends FiberPlugin with DecoderService with PipelineService {

  import gp._

  val decodingSpecs = mutable.LinkedHashMap[Payload[_ <: BaseType], DecodingSpec[_ <: BaseType]]()
  def getDecodingSpec(key: Payload[_ <: BaseType]) = decodingSpecs.getOrElseUpdate(key, new DecodingSpec(key))

  override def addMicroOpDecoding(microOp: MicroOp, decoding: DecodeListType) = {
    val op = microOp.keysMasked
    for ((key, value) <- decoding) {
      getDecodingSpec(key).addNeeds(op, Masked(value))
    }
  }
  override def addMicroOpDecodingDefault(key: Payload[_ <: BaseType], value: Any) = {
    getDecodingSpec(key).default.map((default) => assert(default == Masked(value), f"old default value ${default} is not equal to new default value ${Masked(value)}"))
    getDecodingSpec(key).setDefault(Masked(value))
  }

  val fieldSpecs = mutable.LinkedHashMap[Payload[_ <: BaseType], FieldSpec[_ <: BaseType]]()
  def getFieldSpec(key: Payload[_ <: BaseType]) = fieldSpecs.getOrElseUpdate(key, new FieldSpec(key))
  override def addMicroOpField(microOp: MicroOp, fields: FieldListType): Unit = {
    val op = microOp.keysMasked
    for ((key, bitRange) <- fields) {
      assert(bitRange.getWidth == key.getBitsWidth)
      getFieldSpec(key).addNeeds(op, bitRange)
    }
  }

  override def addMicroOpFieldDefault(key: Payload[_ <: BaseType], bitRange:MultiRange): Unit = {
    getDecodingSpec(key).default.map((default) => assert(default == bitRange, f"old default range ${default} is not equal to new default value ${bitRange}"))
    getFieldSpec(key).setDefault(bitRange)
  }

  override def startNodes(): Seq[Node] = Seq(logic.inNode)
  override def endNodes(): Seq[Node] = Seq(logic.outNode)

  //override def getLinks(): Seq[Link] = logic.connections
  val logic = during build new Area{

    val inNode, decodeNode, outNode = new Node()

    inNode >> decodeNode >-> outNode

    val decode = new decodeNode.Area{
      //stupid Decoder
      for ((key, spec) <- decodingSpecs) {
        if(spec.default.nonEmpty) {
          this(key) match {
            case key: SpinalEnumCraft[_] => key.assignFromBits(spec.default.get.value)
            case key => key.assignFromBits(B(spec.default.get.value).resize(key.getBitsWidth))
          }
        } else {
          key.assignDontCare()
        }

        for ((op, value) <- spec.needs) {
          when(op === instr){
            this(key) match{
              case key: SpinalEnumCraft[_] => key.assignFromBits(value.value)
              case key => key.assignFromBits(B(value.value).resize(key.getBitsWidth))
            }
          }
        }
        //TODO: using decodingSpec.build
      }

      for ((key, spec) <- fieldSpecs) {
        if(spec.default.nonEmpty){
          key.assignFromBits(instr.asBits(spec.default.get) )
        } else {
          key.assignDontCare()
        }

        for ((op, bitRange) <- spec.needs) {
          when(op === instr) {
            key.assignFromBits(instr.asBits(bitRange))
          }
        }
      }

      val illegal_instr = Bool()
      illegal_instr := True
      for (op:Masked <- decodingSpecs.map(_._2.needs.map(_._1)).flatten.toSet) {
        when(op === instr) {
          illegal_instr := False
        }
      }
      assert(illegal_instr, "illegal instruction")
    }
  }
}