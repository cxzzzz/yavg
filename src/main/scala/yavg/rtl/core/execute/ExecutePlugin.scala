package yavg.rtl.core.execute

import spinal.lib.misc.pipeline._
import spinal.core._
import spinal.lib.Flow
import yavg.YavgCoreParam
import yavg.rtl.core.decode.{DecodeList, DecodeListType, DecoderService, FieldListType}
import yavg.isa.{ImmOperand, Instruction, MicroOp, RegDstOperand, RegSrcOperand}
import yavg.rtl.core.issue.regfile.RegfileService
import yavg.lib.DefaultLinkedHashMap
import yavg.rtl.lib.MultiRange
import yavg.rtl.lib.pipeline.PipelineService
import yavg.rtl.lib.plugin.FiberPlugin
import yavg.rtl.core.issue.DispatchService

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
  val instrs = mutable.ArrayBuffer[Instruction]()

  val regSrcOperands = new DefaultLinkedHashMap[MicroOp, mutable.ArrayBuffer[(RegSrcOperand, MultiRange)]](default = ArrayBuffer())
  val regDstOperands = new DefaultLinkedHashMap[MicroOp, mutable.ArrayBuffer[(RegDstOperand, MultiRange)]](default = ArrayBuffer())

  val decodings = new DefaultLinkedHashMap[MicroOp , mutable.ArrayBuffer[(Payload[_ <: BaseType], Any)]](default = ArrayBuffer())
  val decodingDefaults = new mutable.LinkedHashMap[Payload[_ <: BaseType], Any]()
  val fields = new DefaultLinkedHashMap[MicroOp, mutable.ArrayBuffer[(Payload[_ <: BaseType], MultiRange)]](default = ArrayBuffer())
  val fieldDefaults = new mutable.LinkedHashMap[Payload[_ <: BaseType], MultiRange]()

  def getSupportedInstructions: Seq[Instruction] = instrs.toSeq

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
    assert(!uops.contains(uop), f"uop ${uop} (for ${instr}) is already added")
    instrs += instr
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

  def setup(): Unit = {

    val decode = host[DecoderService]
    val regfile = host[RegfileService]
    val dispatch = host[DispatchService]

    // add SEL
    // to decode
    decode.addMicroOpDecodingDefault(sel, False)
    uops.foreach(uop => decode.addMicroOpDecoding(uop, sel, True))
    // to regfile
    dispatch.addExecutor(executor, node => node(sel))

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
    // to regfile
    srcOperandSet.foreach(regfile.addSrcOperand(_))
    dstOperandSet.foreach(regfile.addDstOperand(_))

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
