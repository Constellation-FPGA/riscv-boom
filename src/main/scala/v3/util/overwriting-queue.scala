package boom.v3.util

import chisel3._
import chisel3.util._

/**
  *
  *
  * @param gen
  * @param entries
  */
final class OverwritingQueue[T <: Data](gen: T, val entries: Int)
  extends Module {
  require(entries >= 1, "OverwritingQueue must have at least one entry")
  require(entries <= 64,
    "OverwritingQueue is not currently suitable for large numbers of entries")

  val io = IO(new Bundle {
    /** No ready signal, no backpressure, can accept an entry on every clock
      * cycle. */
    val enq = Flipped(Valid(gen))
    val deq = Decoupled(gen)
    /** Number of entries currently held. */
    val count = Output(UInt(log2Ceil(entries + 1).W))
  })

  assert(!(io.enq.valid && io.deq.ready),
    "OverwritingQueue cannot enqueue and dequeue in the same clock cycle")

  /* Storage memory.
   *
   * Mem is async-read, sync-write. This means it is good for small memories,
   * according to the Internet. If you go above 64 entries, then you should move
   * to SyncReadMem instead. */
  private val mem = Mem(entries, gen)

  /* Wrapping read/write pointers. The Counter inline module handles wrapping,
   * and if entries is a power of 2 generates the simple wrapping addition
   * implementation.
   *
   * We need 2 pointers because we must only
   *
   * The Counter module contains the register to hold the value too. */
  private val wrPtr = Counter(entries)
  /* TODO: rdPtr must always point at the oldest entry in the queue. */
  private val rdPtr = Counter(entries)
  // private val wrPtr = Counter(io.enq.fire, entries)
  // private val rdPtr = Counter(io.deq.fire, entries)

  // TODO: Rename this!
  val atNewest = wrPtr.value === rdPtr.value

  /* This cannot be a Counter because the Counter class does not have a dec()
   * method defined to decrement the underlying value. */
  // private val count = RegInit(0.U(log2Ceil(entries + 1).W))
  // private val empty = count === 0.U
  // private val full = count === (entries - 1).U

  // io.count := count

  private val count = SaturatingCounter(entries)
  private val empty = count.value === 0.U
  private val full = count.value === (entries - 1).U

  io.count := count.value

  /* This queue holds the rdPtr's value on the output bits forever while the
   * queue is not empty. The queue relies on the consumer raising the ready flag
   * to signal that it is ready to receive this queue's output values. */
  io.deq.valid := !empty
  io.deq.bits := mem.read(rdPtr.value)

  /* NOTE: We use the fire computed property on the ValidIO only for consistency
   * with the rest of the module. Because enq being a Valid means that enq.fire
   * is equivalent to enq.valid. */
  when (io.enq.fire) {
    mem.write(wrPtr.value, io.enq.bits)
    wrPtr.inc()
    /* When the read & write pointers are on the same element, it means that
     * newly-inserted element is also the new oldest element. This also handles
     * cases when this wraps. */
    when (atNewest) {
      rdPtr.inc()
    }
  }

  // Reading the queue will always read from the oldest entry to newest.
  when (io.deq.fire) {
    rdPtr.inc()
  }

  /* Increment the internal counter. Need to be careful to not increment beyond
   * the bounds of the counter. */
  /* Increment the internal counter. The SaturatingCounter object ensures that
   * the value "sticks" at the counter's bounds. */
  when (io.enq.fire && !io.deq.fire && !full) {
    // count := count + 1.U
    count.inc()
  } .elsewhen (!io.enq.fire && io.deq.fire && !empty) {
    // count := count - 1.U
    count.dec()
  }

}
