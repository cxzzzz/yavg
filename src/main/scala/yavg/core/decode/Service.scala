package yavg.core.decode

import spinal.core.{BaseType, Bits}
import spinal.lib.misc.pipeline.Payload
import yavg.GlobalParam
import yavg.core.decode.{DecodeList, DecodeListType}
import yavg.isa.MicroOp
import yavg.lib.MultiRange


trait DecoderService {
  def addMicroOpDecoding[T <: BaseType](microOp: MicroOp, key : Payload[T], value: T) : Unit = addMicroOpDecoding(microOp, DecodeList(key -> value))
  def addMicroOpDecoding(microOp: MicroOp, decoding: DecodeListType )
  def addMicroOpDecodingDefault(key : Payload[_ <: BaseType], value : BaseType) : Unit

  def addMicroOpField(microOp: MicroOp, key: Payload[_ <: BaseType], bitRange: MultiRange): Unit = addMicroOpField(microOp, FieldList(key -> bitRange))
  def addMicroOpField(microOp: MicroOp, fields: FieldListType): Unit
  def addMicroOpFieldDefault(key: Payload[_ <: BaseType], bitRange: MultiRange): Unit
}
