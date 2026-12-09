package boom.v3.common

import chisel3._
import chisel3.util._

import org.chipsalliance.cde.config.Parameters
import freechips.rocketchip.rocket

/** Type-level representation of an Alaska handle's ID.
*/
final class HID extends Bundle {
  val id = UInt(Handle.HANDLE_ID_BITS.W)

  def ===(that: HID): Bool = this.id === that.id
  def =/=(that: HID): Bool = !(this.id === that.id)

  /** Return true.B if this HID is within the bounds of the handle table,
    * based on the provided HTSIZE. Otherwise, return false.B. */
  def inTable(htSize: UInt) = id < htSize

  /** Return true.B if this HID is the "zero HID", the handle with ID 0. */
  def hidZero(): Bool = this.id === 0.U
}

object HID {
  def apply(id: UInt) = {
    require(id.getWidth == Handle.HANDLE_ID_BITS,
      "New HIDs must be constructed with the right number of bits")
    val hid = Wire(new HID())
    hid.id := id
    hid
  }
}

/** Type-level representation of an Alaska handle's offset.
*/
final class HandleOffset extends Bundle {
  val offset = UInt(Handle.HANDLE_OFFSET_BITS.W)
}

object HandleOffset {
  def apply(offset: UInt) = {
    val hoff = Wire(new HandleOffset())
    hoff.offset := offset
    hoff
  }
}

/** A hardware description of Alaska's handles for use by Yukon.
 *
 * This covers EVERYTHING that the Alaska runtime will ever issue for handle
 * translation and management. THis includes normal handles and "control"
 * handles. */
final class Handle extends Bundle {
  /** The handle's underlying bits.
   *
   * It is recommended that you do NOT use this unless absolutely necessary.
   * You will likely prefer to use the various accessors and helpers below. */
  val handle = Bits(Handle.HANDLE_WIDTH_BITS.W)

  private def split() = {
    /* FIXME: Make these splits dependent on the Object Handle constants. */
    val magic = handle(63, 62)
    val id = handle(61, 32)
    val offset = handle(31, 0)
    // NOTE: Tuples are 1-indexed.
    (magic, HID(id), HandleOffset(offset))
  }

  /** Return true.B if the bits for this handle "look like" a handle.
   * Returns false.B otherwise.
   *
   * NOTE: For any well-formed handle, this _should_ return true.B. This is
   * provided for completeness more than anything. */
  def isHandle(): Bool = Handle.isHandle(this.handle)

  /** Return true.B if these bits are a control handle. See
   * [[Handle.isControl]]. */
  def isControl(): Bool = Handle.isControl(this.handle)

  /** Return this handle's Handle ID (HID). */
  def hid: HID = split()._2

  /** This handle's offset within the object pointed to by this handle. */
  def offset: HandleOffset = split()._3

  /** Return the command of a handle control operation and whether it was
   * actually a valid handle command.
   *
   * Only meaningful when [[isControl]] is true. See [[HandleControl]]. */
  def controlCommand(): (HandleControl.Type, Bool) = HandleControl.fromBits(offset.offset)

  /** The command of a handle control operation.
   *
   * Only meaningful when [[isControl]] is true. See [[HandleControl]].
   *
   * NOTE: As this function's name implies, it is unsafe to use! It does
   * ABSOLUTELY NO checking of the handle before returning the handle control
   * command from the underlying maybe-Handle's bits. */
  def controlCommandUnsafe(): HandleControl.Type = HandleControl.fromBitsUnsafe(offset.offset)

  /** Return true.B if an access of SIZE (log2 of the bytes) to these bits is a
   * control access: a control handle, an access of one whole command, and an
   * offset at the start of a command. See [[HandleControl]]. */
  def isControlAccess(size: UInt): Bool = isControl() &&
    size === HandleControl.COMMAND_SHIFT.U &&
    offset.offset(HandleControl.COMMAND_SHIFT - 1, 0) === 0.U

  /** Return true.B if a memory operation with command CMD and SIZE (log2 of
   * the bytes) to these bits is a handle control command: a control access
   * (see [[isControlAccess]]) of a known command, by a plain load (M_XRD) for
   * a read command or a plain store (M_XWR) for a write command.
   *
   * The HTLB serves exactly these operations. Any other operation to a control
   * handle, such as a byte load, an AMO or a store to a read command, is a
   * normal virtual address: the DTLB translates it or raises a fault. */
  def isControlCommand(cmd: UInt, size: UInt): Bool = {
    val (command, known) = controlCommand()
    isControlAccess(size) && known &&
      Mux(cmd === rocket.M_XWR, HandleControl.isWriteCmd(command),
        cmd === rocket.M_XRD && HandleControl.isReadCmd(command))
  }

  /** Return true.B if this handle is within the bounds of the handle table,
    * based on the provided HTSIZE. Otherwise, return false.B. */
  def inTable(htSize: UInt) = hid.inTable(htSize)
}

object Handle {
  // private val HANDLE_WIDTH_BITS: Int = xLen
  val HANDLE_WIDTH_BITS: Int = 64
  val HANDLE_WIDTH_BYTES: Int = HANDLE_WIDTH_BITS / 8
  // require(xLen == HANDLE_WIDTH_BITS, "Handles must be xLen wide")

  private val HANDLE_MAGIC_BITS: Int = 2
  val HANDLE_ID_BITS: Int = 30
  val HANDLE_OFFSET_BITS: Int = 32

  require(HANDLE_WIDTH_BITS == (HANDLE_MAGIC_BITS + HANDLE_ID_BITS + HANDLE_OFFSET_BITS),
    s"All parts of a handle must have the same width as xLen, xLen={xLen}")

  /** The "magic" bit pattern that addresses must have to be considered a
    * handle. */
  private val HANDLE_MAGIC = BitPat("b10")

  /** The bit-pattern that handles must have. */
  private val HANDLE_PATTERN: BitPat = {
    val hidPat = BitPat("b" + "?" * HANDLE_ID_BITS)
    val offPat = BitPat("b" + "?" * HANDLE_OFFSET_BITS)
    HANDLE_MAGIC ## hidPat ## offPat
  }
  require(HANDLE_WIDTH_BITS == HANDLE_PATTERN.getWidth,
    s"Handle mask must be same length as xLen, xLen={xLen}")

  def apply(haddr: UInt): Handle = {
    require(haddr.getWidth == Handle.HANDLE_WIDTH_BITS,
      s"Yukon handles must be HANDLE_WIDTH_BITS=${Handle.HANDLE_WIDTH_BITS} bits wide")

    val handle = Wire(new Handle())
    handle.handle := haddr
    handle
  }

  /** Return true.B if ADDR "looks like" a handle, otherwise return false.B.
    *
    * We say "looks like" because it is possible to construct a UInt that
    * matches the requirements we place on handles but does NOT correspond to
    * any handle. In such a scenario, this function will return true.B despite
    * the provided UInt not actually being a handle.
    *
    * @param addr Virtual address of a handle as a 64-bit number, before handle
    * translation.
    */
  def isHandle(addr: UInt): Bool = {
    require(addr.getWidth == HANDLE_WIDTH_BITS,
      "Provided address is not wide enough to be a handle.")
    addr === HANDLE_PATTERN
  }

  /** The bit-pattern of a control handle: an access to the HTLB itself. */
  private val CONTROL_PATTERN: BitPat = {
    val hidPat = BitPat("b" + "?" * HANDLE_ID_BITS)
    val offPat = BitPat("b" + "?" * HANDLE_OFFSET_BITS)
    BitPat("b11") ## hidPat ## offPat
  }
  require(HANDLE_WIDTH_BITS == CONTROL_PATTERN.getWidth,
    s"Control handle mask must be same length as xLen, xLen={xLen}")

  /** Return true.B if ADDR has the control handle pattern (top bits 11).
    *
    * A control handle has the same fields as a handle. The HID field is the
    * target of a handle control command, and the offset field selects the
    * command (see [[Handle.controlCommand]]).
    * This is only meaningful in U-mode with the HTLB on. Elsewhere, top
    * bits 11 are a normal (supervisor) virtual address.
    */
  def isControl(addr: UInt): Bool = {
    require(addr.getWidth == HANDLE_WIDTH_BITS,
      "Provided address is not wide enough to be a handle.")
    addr === CONTROL_PATTERN
  }

  /** Convert a [[Handle]] to an address.
   *
   * This uses the handle's HID and its offset to produce the final location
   * requested for this handle.
   */
  def toAddr(handle: Handle, htBase: UInt): UInt = {
    toAddr(handle.hid, htBase, handle.offset)
  }

  /** Convert a [[HID]] to an address within the provided handle table. You may
   * optionally provide a [[HandleOffset]] to do field-level indexing within a
   * handle.
   *
   * By if you do not provide a [[HandleOffset]], an offset of 0 will be used,
   * which will produce the base/start of the object at that HID.
   */
  def toAddr(hid: HID, htBase: UInt,
             off: HandleOffset = HandleOffset(0.U)): UInt = {
    htBase + (hid.id * HANDLE_WIDTH_BYTES.U) + off.offset
  }
}

/** An enumeration to describe the kinds of handle exceptions that can be
  * raised. */
final object HandleExceptionType extends ChiselEnum {
  val load = Value("b00".U)
  val store = Value("b01".U)
}

/** A Chisel Bundle describing a handle exception. */
final class HandleException(implicit p: Parameters) extends BoomBundle()(p) {
  /** The bit pattern used to denote this type of handle exception.
    *
    * This is used in various places to pass the kind of handle exception back
    * to software through CSRs, because there is a single handle fault cause
    * number. */
  val xcpt_type = HandleExceptionType()

  /** The handle that was faulted on. */
  val handle = new Handle()

  /** Convert this [[HandleException]] to hardware Bits. */
  def toBits(): Bits = {
    val haddr = handle.asUInt
    // The ## and Cat methods are the same here. KGH just wanted documentation
    // on 2 ways to achieve the same thing until this gets unified behind some
    // kind of useful abstraction.
    // val result = Cat(xcpt_type.asUInt.pad(2), haddr(xLen - 2 - 1, 0))
    val result = xcpt_type.asUInt.pad(2) ## haddr.tail(2)
    require(result.getWidth == xLen, "Modified faulting haddr must be xLen wide")
    result
  }
}

/** Companion object to build [[HandleException]]s more conveniently. */
final object HandleException {
  def apply(xcpt: HandleExceptionType.Type, handle: Handle)(implicit p: Parameters): HandleException = {
    val xcpt = Wire(new HandleException())
    xcpt.xcpt_type := xcpt
    xcpt.handle := handle
    xcpt
  }
}

/** Handle control commands. A load or store to a control handle performs a
 * command on the HTLB. The HID field of the control handle is the target of
 * the command, and the offset field selects the command. Each command is
 * either a load or a store command.
 *
 * Commands are indexed as memory-mapped I/O registers are: command C is a
 * 64-bit register at byte offset C * 8. A control access is a 64-bit load or
 * store at an offset that is a multiple of 8, and a command cannot be
 * accessed in parts. Any other access to a control handle (narrower, or at
 * another offset) is not a control access: the LSU handles it as a normal
 * virtual address. The offset is a byte offset, not the command index itself
 * as a CSR number is, so that every control access is naturally aligned.
 * Software uses a plain 64-bit load or store through a C pointer:
 *
 * {{{
 * uint64_t control_read(uint64_t hid, uint64_t command);
 * void control_write(uint64_t hid, uint64_t command, uint64_t value);
 * }}}
 *
 * The HTLB completes a load command without a memory access. It runs a store
 * command after the ROB commits the store and all older stores are done, so
 * a store command never runs on a wrong path. Younger instructions can still
 * see the old HTLB state: software puts a FENCE after the store to order
 * them.
 */
object HandleControl extends ChiselEnum {
  /** Command C is at bit offset C << COMMAND_SHIFT.
   *
   * This is present to ensure that compilers produce a single memory
   * instruction for handle control instructions. For example, if commands are
   * just at the end of the bit pattern, GCC has a hard time proving that these
   * commands are nicely eight-byte aligned, so it will fall back to issuing
   * eight one-byte memory operations to complete what should be a single memory
   * operation. */
  val COMMAND_SHIFT: Int = 3
  val CMD_SIZE: Int = 29
  require(CMD_SIZE + COMMAND_SHIFT == Handle.HANDLE_OFFSET_BITS,
    s"Handle Control Commands must fit inside handle offset bits, $Handle.HANDLE_OFFSET_BITS")

  /** Command for software to test the control path. Should invoke
   * [[HandleControl.testPattern]]. */
  val CMD_MAGIC_TEST = Value(0.U(CMD_SIZE.W))

  /* NOTE: We rely on TEST_PATTERN being 64-bits wide! Be careful of changing it! */
  private val TEST_PATTERN: BigInt = BigInt("79756b6f00000000", 16) // "yuko" in the high word

  /** Generate & return the [[TEST_PATTERN]] for HID. The HID is inserted in
   * the bottom 32 bits.  */
  def testPattern(hid: HID)(implicit p: Parameters): Bits = TEST_PATTERN.U | hid.id

  /** Store. Invalidates the HTLB entry of the target HID. The store data is
   * ignored. */
  val CMD_INVALIDATE = Value(1.U(CMD_SIZE.W))

  /** Load. Returns the object base in the HTLB entry of the target HID, or 0
   * if the HTLB has no entry for it or the entry is a handle fault. The load
   * does not start a walk. */
  val CMD_PROBE = Value(2.U(CMD_SIZE.W))

  /** Dequeue an entry from the lossy handle tracing queue in the HTLB. */
  val CMD_DEQUEUE = Value(3.U(CMD_SIZE.W))

  /** The set of possible commands which only perform reads. These should only
   * be attached to load instructions. */
  private val readCmds = Set(
    CMD_MAGIC_TEST,
    CMD_PROBE,
    CMD_DEQUEUE,
  ).toSeq

  /** The set of possible commands which perform writes, potentially reading in
   * the process. These should only be attached to store instructions. */
  private val writeCmds = Set(
    CMD_INVALIDATE,
  ).toSeq

  /** Return true.B if CMD is a handle control command that reads data. */
  def isReadCmd(cmd: HandleControl.Type): Bool = cmd.isOneOf(readCmds)

  /** Return true.B if CMD is a handle control command that writes data. */
  def isWriteCmd(cmd: HandleControl.Type): Bool = cmd.isOneOf(writeCmds)

  /** Attempt to convert a set of bits to a [[HandleControl]] variant.
   *
   * @return Tuple of handle control variant and a [[Bool]] if the conversion
   *         was possible. */
  def fromBits(bits: Bits): (HandleControl.Type, Bool) = {
    require(bits.getWidth == Handle.HANDLE_OFFSET_BITS,
      s"Incorrect bit width for attempted conversion of bits to handle control command, given ${bits.getWidth}")
    val raw = bits >> HandleControl.COMMAND_SHIFT
    val cmdBits = raw(HandleControl.getWidth - 1, 0)
    HandleControl.safe(cmdBits)
  }

  /** Convert a set of bits to a [[HandleControl]] variant.
   *
   * NOTE: As this function's name implies, it is unsafe to use! It does
   * ABSOLUTELY NO checking of the bits' meaning before returning the handle
   * control command from the bits. */
  def fromBitsUnsafe(bits: Bits): HandleControl.Type = {
    val (cmd, valid) = fromBits(bits)
    cmd
  }
}
