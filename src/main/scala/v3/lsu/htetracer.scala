package boom.v3.lsu

import chisel3._
import chisel3.util._

import org.chipsalliance.cde.config.Parameters
import freechips.rocketchip.util.SetAssocLRU

import boom.v3.common._
import boom.v3.util.OverwritingQueue

/**
  *
  *
  * @param entries The maximum number of HIDs this queue can hold.
  */
case class HTETracerConfig(
  entries: Int,
) {
  require(entries > 0, "HTETracer must have at least one entry")
}
