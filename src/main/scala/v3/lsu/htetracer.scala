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

final class HTETracerIO(cfg: HTETracerConfig)(implicit p: Parameters)
  extends BoomBundle {
  val enq = Flipped(Valid(new HID()))
  /* The reader/consumer must signal that they are ready to dequeue from this
   * module. The OverwritingQueue module states whether or not the data being
   * held on the deq lines is valid. */
  val deq = Decoupled(new HID())
}

final class HTETracer(cfg: HTETracerConfig)(implicit p: Parameters)
  extends BoomModule()(p) {

  val io = IO(new HTETracerIO(cfg))

  private val hteUsageQueue = Module(new OverwritingQueue(
    gen = new HID(),
    entries = cfg.entries,
    )
  )

  /* For now, this module is just a wrapper around the overwriting queue module.
   * This is done for future extension, in case the tracer can have more
   * complicated logic than enqueue and dequeue HIDs from the tracing queue. */

  io <> hteUsageQueue.io

}
