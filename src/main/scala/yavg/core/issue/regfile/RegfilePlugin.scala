package yavg.core.issue.regfile

import spinal.core._
import spinal.lib.misc.pipeline._
import spinal.lib.{Stream, StreamArbiterFactory, StreamDemux}
import yavg.GlobalParam
import yavg.isa.SrcOperand
import yavg.misc.PipelineService
import yavg.lib.FiberPlugin
import yavg.lib.pipeline.{ArbiterLink, DemuxLink, MuxLink}

import scala.collection.mutable
