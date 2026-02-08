package yavg.rtl.core.decode

import spinal.core.{BaseType, Bits}
import spinal.lib.misc.pipeline.Payload
import yavg.YavgCoreParam
import yavg.rtl.core.decode.{DecodeList, DecodeListType}
import yavg.isa.{Instruction, MicroOp}
import yavg.rtl.lib.MultiRange


trait DecoderService {
  def addMicroOpDecoding[T <: BaseType](microOp: MicroOp, key : Payload[T], value: T) : Unit = addMicroOpDecoding(microOp, DecodeList(key -> value))
  def addMicroOpDecoding(microOp: MicroOp, decoding: DecodeListType )
  def addMicroOpDecodingDefault(key : Payload[_ <: BaseType], value : Any) : Unit

  def addMicroOpField(microOp: MicroOp, key: Payload[_ <: BaseType], bitRange: MultiRange): Unit = addMicroOpField(microOp, FieldList(key -> bitRange))
  def addMicroOpField(microOp: MicroOp, fields: FieldListType): Unit
  def addMicroOpFieldDefault(key: Payload[_ <: BaseType], bitRange: MultiRange): Unit
}
