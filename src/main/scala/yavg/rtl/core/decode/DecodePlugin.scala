package yavg.rtl.core.decode

import spinal.core._
import spinal.lib.logic.Masked
import spinal.lib.misc.pipeline.{CtrlLink, Node, Payload}
import yavg.rtl.lib.plugin.FiberPlugin
import yavg.YavgCoreParam
import yavg.isa.MicroOp
import yavg.rtl.core.schedule.ScheduleService
import yavg.rtl.lib.MultiRange.BitMultiRangeExt
import yavg.rtl.lib.{DecodingSpec, MultiRange}
import yavg.rtl.lib.pipeline.PipelineService
import scala.collection.mutable

class DecodePlugin(cp: YavgCoreParam)
    extends FiberPlugin
    with DecoderService
    with PipelineService {

  import cp._

  val decodingSpecs =
    mutable.LinkedHashMap[Payload[_ <: BaseType], DecodingSpec[_ <: BaseType]]()
  def getDecodingSpec(key: Payload[_ <: BaseType]) =
    decodingSpecs.getOrElseUpdate(key, new DecodingSpec(key))

  private def toKeyMasked(key: Payload[_ <: BaseType], value: Any): Masked = {
    value match {
      case ml: MaskedLiteral => Masked(ml)
      case m: Masked         => m
      case other             =>
        val m = Masked(other)
        val fullCare = (BigInt(1) << key.getBitsWidth) - 1
        assert(
          (m.value & ~fullCare) == 0,
          s"Decode value $value exceeds width ${key.getBitsWidth} of $key"
        )
        Masked(m.value, fullCare)
    }
  }

  override def addMicroOpDecoding(
      microOp: MicroOp,
      decoding: DecodeListType
  ) = {
    val op = microOp.keysMasked
    for ((key, value) <- decoding) {
      getDecodingSpec(key).addNeeds(op, toKeyMasked(key, value))
    }
  }
  override def addMicroOpDecodingDefault(
      key: Payload[_ <: BaseType],
      value: Any
  ) = {
    val masked = toKeyMasked(key, value)
    getDecodingSpec(key).default.map((default) =>
      assert(
        default == masked,
        f"old default value ${default} is not equal to new default value ${masked}"
      )
    )
    getDecodingSpec(key).setDefault(masked)
  }

  val fieldSpecs =
    mutable.LinkedHashMap[Payload[_ <: BaseType], FieldSpec[_ <: BaseType]]()
  def getFieldSpec(key: Payload[_ <: BaseType]) =
    fieldSpecs.getOrElseUpdate(key, new FieldSpec(key))
  override def addMicroOpField(
      microOp: MicroOp,
      fields: FieldListType
  ): Unit = {
    val op = microOp.keysMasked
    for ((key, bitRange) <- fields) {
      assert(
        bitRange.getWidth == key.getBitsWidth,
        f"field ${key} width ${key.getBitsWidth} is not equal to bit range ${bitRange}"
      )
      getFieldSpec(key).addNeeds(op, bitRange)
    }
  }

  override def addMicroOpFieldDefault(
      key: Payload[_ <: BaseType],
      bitRange: MultiRange
  ): Unit = {
    getFieldSpec(key).default.map(default =>
      assert(
        default == bitRange,
        f"old default range $default is not equal to new default value $bitRange"
      )
    )
    getFieldSpec(key).setDefault(bitRange)
  }

  override def headNodes: Seq[Node] = Seq(logic.inNode)
  override def tailNodes: Seq[Node] = Seq(logic.outNode)

  val pre = during setup new Area {
    addMicroOpDecodingDefault(ScheduleService.earlyResume, False)
    val decodeRwNode = host[ScheduleService].addResumeWarpNode()
  }

  val logic = during build new Area {

    val inNode, decodeNode, mainNode, outNode = new Node()
    val decodeRwCtrl = CtrlLink()

    inNode >> decodeNode >> ForkL(synchronous = false) >> Seq(mainNode, decodeRwCtrl)
    decodeRwCtrl >> pre.decodeRwNode
    mainNode >-> outNode

    val decodeRw = new decodeRwCtrl.Area {
      pre.decodeRwNode.updatePC.setIdle()
      terminateWhen(!this(ScheduleService.earlyResume))
    }

    val decode = new decodeNode.Area {
      val allOps = (decodingSpecs.values.flatMap(
        _.needs.keys
      ) ++ fieldSpecs.values.flatMap(_.needs.keys)).toSeq.distinct

      for ((key, spec) <- decodingSpecs) {
        this(key).assignFromBits(spec.build(instr, allOps).asBits)
      }

      for ((key, spec) <- fieldSpecs) {
        if (spec.default.nonEmpty) {
          key.assignFromBits(instr.asBits(spec.default.get))
        } else {
          key.assignDontCare()
        }

        for ((op, bitRange) <- spec.needs) {
          when(op === instr) {
            key.assignFromBits(instr.asBits(bitRange))
          }
        }
      }

      val illegal_instr = True
      for (op: Masked <- allOps) {
        when((op === instr).setPartialName(s"instr_match_${op}")) {
          illegal_instr := False
        }
      }
      when(this.valid) {
        assert(!illegal_instr, "illegal instruction")
      }
    }
  }
}
