package yavg.rtl.core.execute

import spinal.lib.misc.pipeline._
import spinal.lib.misc.plugin.FiberPlugin
import spinal.core._
import spinal.lib.Flow
import yavg.GlobalParam
import yavg.rtl.core.decode.{DecodeList, DecodeListType, DecoderService, FieldListType}
import yavg.isa.{ImmOperand, Instruction, MicroOp, RegDstOperand, RegSrcOperand}
import yavg.rtl.core.issue.IssueService
import yavg.rtl.core.issue.regfile.WriteBackPayload
import yavg.rtl.lib.{DefaultLinkedHashMap, MultiRange}
import yavg.rtl.misc.PipelineService

import scala.collection.mutable
import scala.collection.mutable.ArrayBuffer


/**
 * This is a simple skeleton to ease the implementation of simple execution plugins. It assume a single writeback and a single completion
 * For a simple example, look at the IntAluPlugin.
 */
abstract class ExecutePlugin extends FiberPlugin with PipelineService {

  val executor = this
  val sel = Payload(Bool())
  val uops = mutable.ArrayBuffer[MicroOp]()

  val regSrcOperands = new DefaultLinkedHashMap[MicroOp, mutable.ArrayBuffer[(RegSrcOperand, MultiRange)]](default = ArrayBuffer())
  val regDstOperands = new DefaultLinkedHashMap[MicroOp, mutable.ArrayBuffer[(RegDstOperand, MultiRange)]](default = ArrayBuffer())

  val decodings = new DefaultLinkedHashMap[MicroOp , mutable.ArrayBuffer[(Payload[_ <: BaseType], Any)]](default = ArrayBuffer())
  val decodingDefaults = new mutable.LinkedHashMap[Payload[_ <: BaseType], Any]()
  val fields = new DefaultLinkedHashMap[MicroOp, mutable.ArrayBuffer[(Payload[_ <: BaseType], MultiRange)]](default = ArrayBuffer())
  val fieldDefaults = new mutable.LinkedHashMap[Payload[_ <: BaseType], MultiRange]()

  def decodeDefault(_decodings: (Payload[_ <: BaseType], Any)*): this.type = {
    decodingDefaults.addAll(_decodings)
    this
  }

  def fieldDefault(_fields: (Payload[_ <: BaseType], MultiRange)*): this.type = {
    fieldDefaults.addAll(_fields)
    this
  }

  def add(instr:Instruction) = new {
    val uop = instr.uop
    uops += instr.uop

    //for ((operand, bitRange)<- instr.operandToBitRange) {
    for(operand <- instr.operands) {
      operand.operand match {
        case s: RegSrcOperand => regSrcOperands(uop) += Tuple2(s, operand.bitRange)
        case d: RegDstOperand => regDstOperands(uop) += Tuple2(d, operand.bitRange)
        case i: ImmOperand => fields(uop).addOne((i.value, operand.bitRange))
      }
    }

    def decode(_decodings: (Payload[_ <: BaseType], Any)*): this.type = {
      decodings(uop).addAll(_decodings)
      this
    }

    def field(_fields:(Payload[_ <: BaseType], MultiRange)*): this.type = {
      fields(uop).addAll(_fields)
      this
    }
  }
  /*

  def add(microOp: MicroOp) = new {
    uops += microOp

    def decode(decoding: DecodeListType = Nil): this.type = {
      decodings(microOp).addAll(decoding)
      this
    }
    def decode(head: (Payload[_ <: BaseType], Any), tail: (Payload[_ <: BaseType], Any)*): this.type = {
      decodings(microOp).addAll(head +: tail)
      this
    }

    def field(field: FieldListType): this.type = {
      fields(microOp).addAll(field)
      this
    }

    def field(head: (Payload[_ <: BaseType], List[Range]), tail: (Payload[_ <: BaseType], List[Range])*): this.type = {
      fields(microOp).addAll(head +: tail)
      this
    }

    def src(srcOperand: SrcOperand, addrRange: Range): this.type = {
      srcOperands(microOp) += (srcOperand, addrRange)
      this
    }

    def srcs(srcOperandWithRanges: List[Tuple2[SrcOperand, Range]]): this.type = {
      srcOperandWithRanges.foreach{case (srcOperand, addrRange) => src(srcOperand, addrRange)}
      this
    }

    def srcs(head: Tuple2[SrcOperand, Range] , tail: Tuple2[SrcOperand, Range]*): this.type = {
      this.srcs((head +: tail).toList)
      this
    }

    def dst(dstOperand: DstOperand, addrRange: Range): this.type = {
      dstOperands(microOp) += (dstOperand, addrRange)
      this
    }
    def dsts(dstOperandWithRanges: List[Tuple2[DstOperand, Range]]): this.type = {
      dstOperandWithRanges.foreach{case (dstOperand, addrRange) => dst(dstOperand, addrRange)}
      this
    }
    def dsts(head: Tuple2[DstOperand, Range] , tail: Tuple2[DstOperand, Range]*): this.type = {
      this.dsts((head +: tail).toList)
      this
    }
  }
   */

  def setup(): Unit = {

    val decode = host[DecoderService]
    val issue = host[IssueService]

    // add SEL
    // to decode
    decode.addMicroOpDecodingDefault(sel, False)
    uops.foreach(uop => decode.addMicroOpDecoding(uop, sel, True))
    // to issue
    issue.addExecutor(executor, node => node(sel))

    // add operands
    val srcOperandSet = regSrcOperands.map(_._2).flatten.map(_._1).toSet
    val dstOperandSet = regDstOperands.map(_._2).flatten.map(_._1).toSet
    // to decode
    srcOperandSet.foreach(src=>decode.addMicroOpDecodingDefault(src.valid, False))
    dstOperandSet.foreach(dst=> decode.addMicroOpDecodingDefault(dst.valid, False))

    uops.foreach(uop => {
      regSrcOperands(uop).foreach{ case(src,ranges) => {
        decode.addMicroOpDecoding(uop, src.valid, True)
        decode.addMicroOpField(uop, src.addr, ranges)
      }}
      regDstOperands(uop).foreach{ case(dst,ranges) => {
        decode.addMicroOpDecoding(uop, dst.valid, True)
        decode.addMicroOpField(uop, dst.addr, ranges)
      }}
    })
    // to issue
    srcOperandSet.foreach(issue.addSrcOperand(_))
    dstOperandSet.foreach(issue.addDstOperand(_))

    //add decodings and fields
    decodingDefaults.foreach { case (key, value) => decode.addMicroOpDecodingDefault(key, value) }
    fieldDefaults.foreach { case (key, value) => decode.addMicroOpFieldDefault(key, value) }
    uops.foreach(uop => {
      decodings(uop).foreach { case (key, value) => decode.addMicroOpDecoding(uop, DecodeList(key -> value)) }
      fields(uop).foreach { case (key, ranges) => decode.addMicroOpField(uop, key, ranges) }
    })
    //add writeback

  }

}
