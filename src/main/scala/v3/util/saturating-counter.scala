package boom.v3.util

import chisel3._
import chisel3.util.log2Up
import chisel3.experimental.AffectsChiselPrefix

/** A saturating counter that can be incremented and decremented. When this
  * counter reaches the bounds of its defined range, it will not wrap, but stay
  * "stuck" or saturate at the bound, preventing wrapping.
  *
  * @note Like [[Counter]], [[SaturatingCounter]] does not instantiate a new
  *       Chisel [[Module]], the hardware is directly inlined into the module
  *       this counter is placed in.
  */
// NOTE: The private on the arguments here makes the arity-2 constructor
// private.
class SaturatingCounter private (r: Range, oldN: Option[Int] = None)
  extends AffectsChiselPrefix {
  /* This module cannot just internally control an "Counter" instance, because
   * the counter class/module does not have the ability to decrement its step
   * delta. If this counter were to only increase and be able to be reset, then
   * we could do that. But because we need saturating decrement too, we must
   * define our own class/module. */

  require(r.length > 0, s"Counter range cannot be empty, got: $r")
  require(r.start >= 0 && r.end >= 0, s"Counter range must be positive, got: $r")

  private lazy val delta = math.abs(r.step)
  private lazy val width = math.max(log2Up(r.last + 1), log2Up(r.head + 1))

  /** Number of counts before the counter resets
    *
    * @note Only defined for ranges starting at zero with steps of size 1. Use [[range]] for other
    * use cases.
    */
  def n: Int = oldN match {
    case Some(x) => x
    case None    =>
      // Reasonable for typical ranges
      require(
        r.start == 0 && r.step == 1,
        s"Counter.n only defined on ranges starting at 0 with step == 1, got $r. " +
          "Use underlying range."
      )
      r.last + 1
  }

  /** Creates a counter with the specified number of steps.
    *
    * @param n number of steps before the counter resets
    */
  def this(n: Int) = { this(0 until math.max(1, n), Some(n)) }

  /** The current value of the counter. */
  val value = if (r.length > 1) RegInit(r.head.U(width.W)) else WireInit(r.head.U)

  /** The range of the counter values. */
  def range: Range = r

  /** Increment the counter by a step.
    *
    * @note The incremented value is registered and will be visible on the next
    *       clock cycle.
    * @return Whether the counter will wrap on the next clock cycle.
    */
  def inc(): Bool = {
    if (r.length > 1) {
      val wrap = value === r.last.U

      if (r.step > 0) {
        // Increasing range
        when (!wrap) {
          value := value + delta.U
        }
      } else {
        // Decreasing range
        when (!wrap) {
          value := value - delta.U
        }
      }

      // We only need to explicitly wrap counters that don't start at zero, or
      // end on a power of two. Otherwise we just let the counter overflow
      // naturally to avoid wasting an extra mux.
      // if (!(r.head == 0 && isPow2(r.last + delta))) {
      //   when(wrap) { value := r.head.U }
      // }

      wrap
    } else {
      true.B
    }
  }

  /** Decrement the counter by a step.
    *
    * @note The decremented value is registered and will be visible on the next
    *       clock cycle.
    * @return Whether the counter will wrap on the next clock cycle.
    */
  def dec(): Bool = {
    if (r.length > 1) {
      val wrap = value === r.last.U

      if (r.step > 0) {
        // Decrementing by a positive step means subtracting the delta
        when (!wrap) {
          value := value - delta.U
        }
      } else {
        // Decrementing by a negative step means adding the delta
        when (!wrap) {
          value := value + delta.U
        }
      }

      // We only need to explicitly wrap counters that don't start at zero, or
      // end on a power of two. Otherwise we just let the counter overflow
      // naturally to avoid wasting an extra mux.
      // if (!(r.head == 0 && isPow2(r.last + delta))) {
      //   when(wrap) { value := r.head.U }
      // }

      wrap
    } else {
      true.B
    }
  }

  /** Resets the counter to its initial value */
  def reset(): Unit = {
    value := r.head.U
  }
}

object SaturatingCounter {
  /** Instantiate a [[SaturatingCounter! counter]] with the specified number of
    * counts.
    */
  def apply(n: Int): SaturatingCounter = new SaturatingCounter(n)

  /** Creates a counter that steps through a specified range of values.
    *
    * @param r the range of counter values
    * @param reset resets the counter to its initial value during this cycle
    * @return tuple of the counter value and whether the counter will wrap (the
    *         value is at
    * maximum and the condition is true).
    */
  def apply(r: Range, reset: Bool = false.B): (UInt, Bool) = {
    val c = new SaturatingCounter(r)
    val wrap = WireInit(false.B)

    when(reset) {
      c.reset()
    }

    (c.value, wrap)
  }
}
