package boom.v3.lsu

import chisel3._
import chisel3.util._

import org.chipsalliance.cde.config.Parameters
import freechips.rocketchip.rocket
import freechips.rocketchip.rocket.HellaCacheIO
import freechips.rocketchip.util.Split

import boom.v3.common._

/** A request made to an HTLB.
 *
 * Requires the "handle address" to operate on and the command (CMD) that will
 * be performed.
 */
class HTLBReq(implicit p: Parameters) extends BoomBundle()(p) {
  val haddr = new Handle()
  val cmd = Bits(rocket.M_SZ.W)
  /** log2 of the access size in bytes. */
  val size = UInt(2.W)
  /** Should this request "passthrough" the HTLB and just return?
   *
   * This is used for translation requests that go to the HTLB for addresses
   * ([[HTLBReq.haddr]]) that are virtual addresses and NOT actually handles.
   * This is set up this way because of how Yukon needs to interoperate with
   * BOOM's LSU and the TLB.
   *
   * Any passthrough request should be ignored by the HTLB and an [[HTLBResp]]
   * immediately returned where [[HTLBResp.miss]] is false.B and
   * [[HTLBResp.addr]] is the given address converted to a virtual address.
   * */
  val passthrough = Bool()
}

/** A store command from a committed store to a control handle. See
 * [[HandleControl]]. */
class HTLBCmd(implicit p: Parameters) extends BoomBundle()(p) {
  val hid     = new HID() // the target of the command
  val command = HandleControl()
  val data    = UInt(xLen.W)
}

/** Exception types that the HTLB can raise for a handle fault.
 *
 * NOTE: You should not rely on this being a [[Bundle]]. It may become an
 * [[Enum]] in future iterations.
 */
class HTLBExceptions extends Bundle {
  val ld = Bool()
  val st = Bool()
}

/** Response from HTLB for a handle that was translated to a virtual address.
 *
 * This indicates whether or not the translation was a miss in the HTLB, which
 * is communicated back to the LSU to send out a full virtual memory request to
 * L1d$ (and therefore memory) to translate the handle.
 *
 * This will return the virtual address of the handle if the translation was
 * not a miss.
 */
class HTLBResp(implicit p: Parameters) extends BoomBundle()(p) {
  /** The virtual address that corresponds to the handle given in the request.
   * It must go through page translation before the actual-requested memory
   * operation happens.
   *
   * NOTE: This field is xLen wide despite returning a virtual address when
   * translating a handle, because this is also how a handle fault returns
   * the encoded handle that faulted. */
  val addr = UInt(xLen.W)
  val miss = Bool()
  /** If the handle is not present or an load/store was attempted with the wrong
   * access permissions on the handle, a handle fault will be raised. The kind
   * of handle fault is given by HTLBExceptions. */
  val handle_fault = new HTLBExceptions
}

/** Class to represent the result of translating an Alaska handle.
 *
 * NOTE: This bundle does NOT track any information about which handle
 * was translated to produce the contained results. */
class HTE(implicit p: Parameters)
  extends BoomBundle()(p) {
  /** Is this handle entry in the table marked as invalid?
   *
   * XXX: This is NOT a validity signal in the sense of [[Valid]]! This valid
   * does NOT describe that the rest of the signals inside this bundle being
   * valid. Instead it describes the validity of the handle table entry's
   * mapping. */
  val invalid = Bool()
  /** If true.B, then this handle cannot be read/loaded from. */
  val no_read = Bool()
  /** If true.B, then this handle cannot be written/stored to. */
  val no_write = Bool()

  /** The address a handle was translated to. */
  val addr = UInt(maxSVAddrBits.W)

  /** The "immediate fault" property of a handle is determined by the
   * combination of bits at the top of the handle translation. */
  def immediateFault(): Bool = {
    /* The bit pattern of b011 at the top of the translated handle is the
     * encoding we have chosen for now. */
    !invalid && no_read && no_write
  }
}

final object HTE {
  def apply(invalid: Bool, no_read: Bool, no_write: Bool, addr: UInt)
           (implicit p: Parameters): HTE = {
    val hte = Wire(new HTE())
    require(addr.getWidth == hte.addr.getWidth,
      "Provided address must be correct width to be a translated handle")
    hte.invalid := invalid
    hte.no_read := no_read
    hte.no_write := no_write
    hte.addr := addr
    hte
  }

  def apply()(implicit p: Parameters): HTE = {
    val hte = Wire(new HTE())
    hte.invalid := false.B
    hte.no_read := false.B
    hte.no_write := false.B
    hte.addr := 0.U
    hte
  }
}

/** A fully translated handle. Tracks the handle HID that was translated, the
 * virtual address that it maps to, and if the handle translation was
 * exceptional (producing a handle fault).
 * The translation field will only contain a valid [[HTE]] if the
 * exception flag is `false.B`. */
final class HandleTranslation(implicit p: Parameters)
  extends BoomBundle()(p) {
  /** The HID that should fill (be inserted into) the handle cache. */
  val hid = new HID()
  /** Was this handle translation "faulty", producing a handle fault?
   * If this is true.B, then the translation field is invalid. */
  val fault = Bool()
  /** The address this translated handle maps to. */
  val xlation = new HTE()
}

/** Events for PerfCounters in the LSU. Nothing in the HTLB reads these back. */
final class HTLBPerfIO()(implicit p: Parameters) extends BoomBundle()(p) {
  /** Did the incoming HTLB request trigger/start a handle table walk? */
  val walk_start = Bool()
  /** The LSU lane whose miss started the walk. */
  val walk_lane  = UInt(log2Ceil(memWidth+1).W) // +1 to prevent 0-width wires
  /** Was a handle translation sent to the [[HTCache]] to fill a cache slot? */
  val fill       = Bool()
}

/** Describes the configuration of an [[HTLB]]'s and its internal components.
 *
 * @param htwCfg The Handle Table Walker ([[HTWConfig]]) configuration.
 * @param htCacheCfg The Handle Table Cache ([[HTCacheConfig]]) configuration.
 */
case class HTLBConfig(
  htwCfg: HTWConfig,
  htCacheCfg: HTCacheConfig,
)

/** Handle Translation Lookaside Buffer.
 *
 * This is an abstract class that describes how all HTLBs interface with other
 * modules.
 *
 * This functions similarly to the translation lookaside buffer (TLB) used for
 * virtual memory. Instead of handling virtual address pages, this operates on
 * and works with handles. HOWEVER, the HTLB receives BOTH handles and normal
 * pointers! You (as the writer of an HTLB implementation) MUST pass those
 * normal address pointers onto the TLB yourself, otherwise your virtual memory
 * translation requests will never be translated.
 *
 */
sealed abstract class HTLB(cfg: HTLBConfig)(implicit p: Parameters)
  extends BoomModule()(p) {
  val io = IO(new Bundle {
    val req = Flipped(Vec(memWidth, Decoupled(new HTLBReq)))
    val resp = Vec(memWidth, new HTLBResp)
    val mem = new HellaCacheIO
    val kill = Input(Bool())
    /** Enable/Disable the HTLB and its state machinery.
     * TODO: What are the effects when you turn off the HTLB midway through
     * operation? */
    val htlb_enabled = Input(Bool())
    /** Is the HTLB in a ready state? */
    val miss_rdy = Output(Bool())
    val perf = Output(new HTLBPerfIO)
    /** The base address of the Handle Table in memory. */
    val htBase = Input(UInt(xLen.W))
    /** The base address where HTLB dumps should be placed in memory. */
    val htDump = Input(UInt(maxSVAddrBits.W))
    /** Handle to be invalidated in the HTLB. */
    val htInval = Input(new HID())
    /** Feedback to handle invalidation CSR that invalidation is complete. */
    val htInvald = Output(Bool())
    /** Raise to true.B to completely empty/clear out the HTLB. */
    val clear_htlb = Input(Bool())
    /** The size of the handle table in memory in bytes. */
    val htSize = Input(UInt(xLen.W))
    /** Results of load commands. Valid when the request is a control access
     * (see [[HandleControl]]), [[HTLBReq.cmd]] is a read, and the command is
     * a load command.
     * The bits are the 64-bit result. This ignores io.req.valid; the LSU
     * qualifies it with the load that fires. */
    val ctrl = Output(Vec(memWidth, Valid(UInt(xLen.W))))
    /** True when the request is a control access (see [[HandleControl]]),
     * [[HTLBReq.cmd]] is a plain store, and the command is a store command. */
    val ctrl_st = Output(Vec(memWidth, Bool()))
    /** Store commands from committed control stores. The HTLB finishes a
     * command in the cycle that it accepts it. */
    val cmd = Flipped(Decoupled(new HTLBCmd))
  })

  /** Convert a handle to a virtual address.
   * Meant to be used for passthrough requests. */
  protected def effectiveAddress(haddr: Handle): UInt = {
    val sum = haddr.asUInt
    val ea_sign = Mux(
      sum(vaddrBits - 1),
      ~sum(63, vaddrBits) === 0.U,
      sum(63, vaddrBits) =/= 0.U
    )

    Cat(ea_sign, sum(vaddrBits - 1, 0)).asUInt
  }

  /** Is this response for a handle request? */
  protected val resp_for_handle = LSU.widthMap(memWidth)(w => {
    io.htlb_enabled && io.req(w).valid && io.req(w).bits.haddr.isHandle() && !io.req(w).bits.passthrough
  })

  // These are bit patterns, not UInts, but this is the easiest way to make
  // the type system happy right now.
  private val HANDLE_FAULT_LD = "b00".U
  private val HANDLE_FAULT_ST = "b01".U
  protected def handle_fault_haddr_resp(handle: Handle, cmd: UInt) = {
    require(cmd.getWidth == rocket.M_SZ,
      "Memory command is wrong width to build handle fault response addr for xTVAL CSR")

    val xcpt = Wire(new HandleException)
    xcpt.xcpt_type := DontCare
    xcpt.handle := handle

    // TODO: All commented-out code blocks in here can be re-enabled when
    // there is a boolean controlling if we should even be generating a
    // response, i.e., the resp_for_handle boolean would be passed into here.
    when (rocket.isWrite(cmd)) {
      xcpt.xcpt_type := HandleExceptionType.store
    } .elsewhen (rocket.isRead(cmd)) {
      xcpt.xcpt_type := HandleExceptionType.load
    }//  .otherwise {
    //   assert(false.B, "Handle command was NEITHER load nor store!")
    // }
    xcpt
  }

  /** The entry for the request's HID: the object base on a hit, 0 on a miss.
   * Each HTLB drives it for the CMD_PROBE command. */
  protected val ctrl_probe = Wire(Vec(memWidth, UInt(xLen.W)))

  /* Handle control commands. The valid decode is parallel to the HTLB lookup
   * and does not read the entries. Only the probe data reads them, and the
   * LSU puts that into a register. An access that is not a control access,
   * or has an unknown command, is not valid. The LSU then handles it as a
   * normal virtual address: the DTLB translates it or raises a fault.
   * TODO: Raise a handle fault for such an access to a control handle. */
  for (w <- 0 until memWidth) {
    val haddr   = io.req(w).bits.haddr
    /* NOTE: We must use the unsafe accessor here because this block is inside
    * the abstract HTLB and EVERY incoming handle translation request goes
    * through this code, including non-handle control operations. */
    val command = haddr.controlCommandUnsafe()
    val magic   = HandleControl.MAGIC.U(xLen.W) | haddr.hid.id
    val access  = io.htlb_enabled && haddr.isControlAccess(io.req(w).bits.size)

    io.ctrl(w).valid := access && io.req(w).bits.cmd === rocket.M_XRD &&
      HandleControl.isReadCmd(command)
    io.ctrl(w).bits  := Mux(command === HandleControl.CMD_PROBE, ctrl_probe(w), magic)

    io.ctrl_st(w) := access && io.req(w).bits.cmd === rocket.M_XWR &&
      HandleControl.isWriteCmd(command)
  }

  assert(implies(io.mem.req.valid,
                 (io.mem.req.bits.addr & ((1.U << io.mem.req.bits.size)) - 1.U) === 0.U),
    "[htlb] HellaCache request from HTLB is misaligned!")

  /* Requirements on HTLB requests. */
  for (w <- 0 until memWidth) {
    /* If the HTLB is on and we get a valid request, check that the requests
     * fields are sane. */
    assert(implies(io.htlb_enabled && io.req(w).valid,
                   implies(!io.req(w).bits.haddr.isHandle(),
                           io.req(w).bits.passthrough)),
      cf"[htlb] Handle translation request for non-handle address ${io.req(w).bits.haddr} must be marked as passthrough")
  }

  /* Requirements on HTLB responses for the given handle translation request. */
  for (w <- 0 until memWidth) {
    /* A handle translation request for something that does not "look like" a
     * handle or is marked as passthrough must NEVER miss. */
    assert(implies(!resp_for_handle(w), !io.resp(w).miss),
      "[htlb] Non-handle request must response as a \"miss\"")

    /* Only translation requests for handles can produce handle faults. */
    assert(implies(!resp_for_handle(w),
                   !io.resp(w).handle_fault.ld && !io.resp(w).handle_fault.st),
      "[htlb] Only translations requests for handles can produce handle faults")
  }
}

/** Handle Translation Lookaside Buffer that always produces handle faults.
 *
 * This is provided as an option because it is always valid for a handle to not
 * be translate-able by hardware and need to fall back to software to do the
 * right thing.
 * This is similar in spirit to how a hardware page table walker might give up
 * and require the operating system kernel to manually do a page table walk.
 */
final class FaultingHTLB(cfg: HTLBConfig)(implicit p: Parameters)
  extends HTLB(cfg)(p) {
  // Memory Request Construction
  val walk_addr = WireInit(0.U(xLen.W))

  /* Make all the connections to the HellaCache L1d$ that the HTW will need. */
  // IO assignments for walker
  io.mem.req.valid := false.B
  io.mem.req.bits.phys := true.B
  io.mem.req.bits.cmd := rocket.M_XRD
  io.mem.req.bits.size := log2Ceil(xBytes).U
  io.mem.req.bits.signed := false.B
  io.mem.req.bits.addr := walk_addr
  io.mem.req.bits.idx.foreach(_ := walk_addr)
  io.mem.req.bits.dprv := rocket.PRV.S.U
  io.mem.req.bits.dv := false.B
  io.mem.req.bits.tag := DontCare
  io.mem.req.bits.no_resp := false.B
  io.mem.req.bits.no_alloc := DontCare
  io.mem.req.bits.no_xcpt := DontCare
  io.mem.req.bits.data := DontCare
  io.mem.req.bits.mask := DontCare
  io.mem.s1_kill := false.B
  io.mem.s1_data.data := 0.U
  io.mem.s1_data.mask := 0.U
  io.mem.s2_kill := false.B
  io.mem.keep_clock_enabled := false.B
  // Uncached response handling (if ever valid)
  io.mem.uncached_resp.foreach(_.ready := true.B)

  io.miss_rdy := true.B
  io.htInvald := false.B
  io.cmd.ready := true.B
  ctrl_probe.foreach(_ := 0.U) // no entries: every probe misses

  io.perf.walk_start := false.B
  io.perf.walk_lane  := 0.U
  io.perf.fill       := false.B

  for (w <- 0 until memWidth) {
    val req = io.req(w)

    /* Stub translation result.
     *
     * Every hardware translation is just immediately a handle fault. This lets
     * us exercise the fault logic without needing the hardware to spend the
     * time, connect to other modules, and actually do the work of
     * translation. This also means this module is always ready. */
    req.ready := true.B
    val present = false.B
    val r_perm  = false.B
    val w_perm  = false.B

    val cmd_read  = rocket.isRead(req.bits.cmd)
    val cmd_write = rocket.isWrite(req.bits.cmd)

    /* Despite this module always returning a handle fault, a handle fault is
     * NOT a miss! A miss means that the handle was valid, but that the HTLB
     * has not previously (up to replacement policies) seen that handle and
     * therefore does not have the handle in its HTLB. Because this HTLB will
     * always raise a handle fault, this module can also NEVER miss.
     *
     * If we receive a request for a virtual address and not a handle, that is
     * denoted as a passthrough request. We cannot miss, since by definition
     * the translation request was not for a handle, and we instead just return
     * the virtual address. */
    io.resp(w).miss := false.B

    io.resp(w).addr := Mux(resp_for_handle(w),
      {
        val fault = handle_fault_haddr_resp(req.bits.haddr, req.bits.cmd)
        fault.toBits()
      },
      effectiveAddress(io.req(w).bits.haddr))

    /* NOTE: If a handle is marked as writable, then this block of hardware
     * will also IMPLICITLY treat it as readable.
     * This is generally the idea, because what good is a handle structure
     * that you can write to that you cannot read from? */
    io.resp(w).handle_fault.ld := resp_for_handle(w) && cmd_read  && (!present || !r_perm)
    io.resp(w).handle_fault.st := resp_for_handle(w) && cmd_write && (!present || !w_perm)
  }
}

/** An invalidation request for the structures that cache handles, the [[HTW]]
 * and [[HTCache]].
 */
final class HandleInvalidation extends Bundle {
  /** The handle to invalidate in Yukon's internal caches. Ignored if [[all]] is
   * true.B. */
  val hid = new HID()
  /** Should every entry be invalidated? If true.B, the value of [[hid]] is
   * ignored. */
  val all = Bool()
}

/** The Yukon HTLB.
  *
  * This HTLB variant *actually* translates handles to virtual addresses in
  * hardware.
  *
  * If a handle comes in, and it misses in YukonHTLB, it replies with the "oops
  * the TLB missed" signal and then does a Handle Table Walk (HTW). The LSU
  * handles this miss response the same way as a missed TLB translation: the
  * LDQ/STQ entry will be retried later.
  * Eventually, the handle will be retried by the LSU at some point again. The
  * handle translation request behaves the same as the first time, but because
  * the Handle Table Walker (HTW) did a lookup in parallel with other requests
  * and behind-the-scenes, this 2nd translation attempt will hit in the HTLB.
  * The HTLB then rewrites the LD/ST request's address, and passes it off to the
  * TLB.
  */
final class YukonHTLB(cfg: HTLBConfig)(implicit p: Parameters)
    extends HTLB(cfg)(p) {

  // The lookup and the walker serve lane 0 only.
  require(memWidth == 1, s"YukonHTLB supports memWidth == 1 only, not $memWidth")

  /* The HTW & HTCache are in the same clock and reset domain as the HTLB.
   * This means that both modules' internal storage will be reset at the same
   * time as the outer YukonHTLB. So we do not need any special logic for
   * invalidating their contents when reset is triggered.
   *
   * Every LSU lane (memWidth) has its own lookup port to the HTCache. However,
   * there is only one walker (HTW) and it is shared between all lanes.*/
  val cache = Module(new HTCache(cfg.htCacheCfg))
  val htw = Module(new HTW(cfg.htwCfg))
  htw.io.htBase := io.htBase
  htw.io.mem <> io.mem
  io.miss_rdy := htw.io.req.ready
  cache.io.fill := htw.io.fill

  io.perf.fill := htw.io.fill.valid && !htw.io.fill.bits.fault

  val hids = LSU.widthMap(memWidth)(w => io.req(w).bits.haddr.hid)

  /* The Yukon HTLB experiencing a miss means that the incoming translation
  * request is not already in the HTCache and must be queued up for
  * translation. The LSU then sees the miss and tries to issue something else
  * in the next clock cycle. Meanwhile, in parallel, the HTW is walking the
  * handle table in-memory and will eventually finish the translation. At that
  * point, it is fed to the HTCache. Eventually, the LSU will reissue/retry the
  * translation that missed. And this time, it will hit in the HTCache and be
  * returned.
  *
  * Remember that the HTCache "hits" for handle faults too! So we must
  * distinguish between lookup hits from actual misses and handle faults. */
  val htlb_miss = LSU.widthMap(memWidth)(w => {
    io.req(w).valid && !io.req(w).bits.passthrough && !cache.io.lookup(w).hit
  })

  for (w <- 0 until memWidth) {
    cache.io.lookup(w).hid.valid := io.req(w).valid && !io.req(w).bits.passthrough
    cache.io.lookup(w).hid.bits  := hids(w)
  }

  // CMD_PROBE: the same lookup, without the passthrough mask.
  for (w <- 0 until memWidth) {
    cache.io.probe(w).hid := hids(w)
    ctrl_probe(w) := Mux(cache.io.probe(w).hit, cache.io.probe(w).data.addr.pad(xLen), 0.U)
  }

  // Walker arbitration: the lowest lane that misses starts the walk. A miss on
  // another lane in the same cycle reports a miss and retries, as a miss while
  // the walker is busy does.
  val lane_miss = LSU.widthMap(memWidth)(w => io.req(w).fire && htlb_miss(w))
  val any_miss  = lane_miss.asUInt.orR
  // Which lane number will be walked? Lower lanes are prioritized higher.
  val walk_lane = if (memWidth == 1) 0.U else PriorityEncoder(lane_miss.asUInt)
  val walk_hid  = hids(walk_lane)

  midas.targetutils.PerfCounter(PopCount(lane_miss), "htlb_miss", "htlb_miss")
  midas.targetutils.PerfCounter(PopCount(
    LSU.widthMap(memWidth)(w => {
      io.req(w).fire && !io.req(w).bits.passthrough && cache.io.lookup(w).hit && cache.io.lookup(w).handle_fault
  })), "htlb_fault_hit", "htlb_fault_hit")
  midas.targetutils.PerfCounter(PopCount(
    LSU.widthMap(memWidth)(w => {
      io.req(w).fire && !io.req(w).bits.passthrough && cache.io.lookup(w).hit && !cache.io.lookup(w).handle_fault
  })), "htlb_good_hit", "htlb_good_hit")
  midas.targetutils.PerfCounter(any_miss && htw.io.perf.ht0_cache_hit, "htlb_ht0_hit", "htlb_ht0_hit")

  // ------------------------------------------------------------------------------------------------
  // ------------------------------------------------------------------------------------------------
  // Response & Output Logic
  // ------------------------------------------------------------------------------------------------
  // ------------------------------------------------------------------------------------------------

  for (w <- 0 until memWidth) {
    // Did the HTCache produce a hit for a handle (real or fault)
    val handleHit = resp_for_handle(w) && cache.io.lookup(w).hit
    val hte: HTE = cache.io.lookup(w).data

    /* Determine the kind of handle fault that this should be, based on the
     * operation that was requested and the current set of "permission" bits
     * set on the HTE. */

    // This was a fault in translation (HTW had problems).
    val xlationFault = handleHit && cache.io.lookup(w).handle_fault

    // HTE fields are only meaningful for translations without faults.
    val xlationGood = handleHit && !cache.io.lookup(w).handle_fault

    /* An "immediate handle fault" is a construct that NCW requested. The idea
     * is that ANY operation on these HTEs will IMMEDIATELY cause a handle
     * fault. NCW has plans to use this in the Alaska rutime to do things. */
    val immediateFault = xlationGood && hte.immediateFault()

    // Any operation (load or store) to an invalid handle must be a fault.
    val invalidFault = xlationGood && hte.invalid

    // Figure out what kind of usage handle fault this is.
    val readFault  = xlationGood && rocket.isRead(io.req(w).bits.cmd) &&
                     !hte.invalid && hte.no_read && !hte.no_write
    val writeFault = xlationGood && rocket.isWrite(io.req(w).bits.cmd) &&
                     !hte.invalid && hte.no_write && !hte.no_read

    val faults = VecInit(
      Seq(xlationFault, immediateFault, invalidFault, readFault, writeFault)
    )

    assert(PopCount(faults) <= 1.U,
      "Can only throw ONE exception type/cause for a handle fault!")

    io.req(w).ready := true.B
    io.resp(w).miss := htlb_miss(w)

    // XXX: We rely on Chisel's last-assigment rule/property with this!
    io.resp(w).handle_fault.ld := false.B
    io.resp(w).handle_fault.st := false.B
    // XXX: Beware, the when-chain is order dependent!
    when(xlationFault) {
      // Could not translate the handle
      io.resp(w).handle_fault.ld := rocket.isRead(io.req(w).bits.cmd)
      io.resp(w).handle_fault.st := rocket.isWrite(io.req(w).bits.cmd)

    } .elsewhen(invalidFault) {
      // Handle was translated but invalid
      io.resp(w).handle_fault.ld := rocket.isRead(io.req(w).bits.cmd)
      io.resp(w).handle_fault.st := rocket.isWrite(io.req(w).bits.cmd)
    } .elsewhen(immediateFault) {
      // Handle was valid, but marked as immediate fault
      io.resp(w).handle_fault.ld := rocket.isRead(io.req(w).bits.cmd)
      io.resp(w).handle_fault.st := rocket.isWrite(io.req(w).bits.cmd)
    } .elsewhen(readFault) {
      // Handle was valid, but read performed on no-read handle
      io.resp(w).handle_fault.ld := rocket.isRead(io.req(w).bits.cmd)
      io.resp(w).handle_fault.st := rocket.isWrite(io.req(w).bits.cmd)
    } .elsewhen(writeFault) {
      // Handle was valid, but write performed on no-write handle
      io.resp(w).handle_fault.ld := rocket.isRead(io.req(w).bits.cmd)
      io.resp(w).handle_fault.st := rocket.isWrite(io.req(w).bits.cmd)
    }

    io.resp(w).addr := Mux(resp_for_handle(w),
      Mux(!htlb_miss(w),
        Mux(faults.reduce(_ || _),
          {
            val fault = handle_fault_haddr_resp(io.req(w).bits.haddr, io.req(w).bits.cmd)
            fault.toBits()
          },
          // Be explicit about the width & zero extension that happens here.
          // io.resp(w).addr is xLen wide, but hte.addr is maxSVAddrBits=39 and
          // haddr.offset.asUInt is 32 bits.
          hte.addr.pad(xLen) + io.req(w).bits.haddr.offset.asUInt.pad(xLen)),
        0.U),
      effectiveAddress(io.req(w).bits.haddr)
    )
  }

  // Invalidation

  // htInval is a CSR that software writes to request an invalidation.
  // The CSR clears itself when htInvald asserts, so we don't need pulse logic.
  val inval_one = htw.io.req.ready && !io.htInval.hidZero()
  val inval_all = inval_one && io.htInval === HID(Fill(Handle.HANDLE_ID_BITS, 1.B))
  // TODO: Re-add this assertion and make it work!
  // assert(!(inval_one && inval_all),
  //   "[yukonhtlb] Cannot invalidate a single handle and all handles at same time")

  // Prioritize invalidation over handling a miss.
  htw.io.req.valid := any_miss && !inval_one
  htw.io.req.bits  := walk_hid
  htw.io.htw_enabled := io.htlb_enabled

  /* It does not make sense for the HTW to have a way to invalidate a single
   * HID. The HTW (as it currently stands) has an HT0->HT1 cache inside of it
   * and does NOT cache HIDs. So there is no single HID to invalidate in the
   * HTW. However, if an "invalidate all HIDs" is requested, it makes sense to
   * invalidate all HT0->HT1 mappings as well, because that is a fairly
   * "destructive" operation overall. */
  htw.io.inval.valid := io.clear_htlb || inval_all
  htw.io.inval.bits.all := io.clear_htlb || inval_all
  htw.io.inval.bits.hid := DontCare // HTW does not cache HIDs

  // Control store commands. A walk in progress reads the HTE before the
  // command and fills after it, so wait for the HTW to be ready: then the
  // walk's entry is invalidated too. A walk that starts in this cycle reads
  // the HTE after all older stores are done (the LSU waits for them), so its
  // fill is current. An htInval invalidation in the same cycle goes first.
  io.cmd.ready := htw.io.req.ready && !inval_one
  val cmd_inval = io.cmd.fire && io.cmd.bits.command === HandleControl.CMD_INVALIDATE

  cache.io.inval.valid := io.clear_htlb || inval_one || inval_all || cmd_inval
  cache.io.inval.bits.all := io.clear_htlb || inval_all
  cache.io.inval.bits.hid := Mux(inval_one, io.htInval, io.cmd.bits.hid)

  io.htInvald := inval_one || inval_all

  // ------------------------------------------------------------------------------------------------
  // ------------------------------------------------------------------------------------------------
  // PerfCounters (see thesis todo/01-htlb-counters.md). These only observe state.
  // The description equals the label: thesis src/yukon/bench.py names result columns by description.
  // ------------------------------------------------------------------------------------------------
  // ------------------------------------------------------------------------------------------------

  val timeline = new TimelineTracker()

  when(io.clear_htlb) {
    midas.targetutils.SynthesizePrintf(
      printf("HTLB.clear_htlb: cycle=%d all entries invalidated\n", timeline.cycle)
    )
  }

  when(inval_one) {
    midas.targetutils.SynthesizePrintf(
      printf("HTLB.htInval: cycle=%d hid=0x%x\n", timeline.cycle, io.htInval.asUInt)
    )
  }

  when(cmd_inval) {
    midas.targetutils.SynthesizePrintf(
      printf("HTLB.cmd.inval: cycle=%d hid=0x%x\n", timeline.cycle, io.cmd.bits.hid.id)
    )
  }
  midas.targetutils.PerfCounter(cmd_inval, "htlb_ctrl_inval", "htlb_ctrl_inval")

  midas.targetutils.PerfCounter(io.clear_htlb, "htlb_clear", "htlb_clear")
  midas.targetutils.PerfCounter(inval_one && !inval_all, "htlb_inval_one", "htlb_inval_one")
  midas.targetutils.PerfCounter(inval_all, "htlb_inval_all", "htlb_inval_all")
  midas.targetutils.PerfCounter(!io.htInval.hidZero() && !htw.io.req.ready,
    "htlb_inval_wait", "htlb_inval_wait")

  val walk_start = htw.io.req.ready && io.htlb_enabled && !io.clear_htlb && !inval_one && any_miss

  io.perf.walk_start := walk_start
  io.perf.walk_lane  := walk_lane

  locally {
    val hid_translating = htw.io.perf.walking_hid.valid && !io.clear_htlb
    val hid_req = htw.io.perf.walking_hid.bits

    // Misses in the cycle a walk starts that did not start it (a lower lane did).
    val miss_walker_taken = LSU.widthMap(memWidth)(w => lane_miss(w) && walk_start && walk_lane =/= w.U)
    val miss_busy = LSU.widthMap(memWidth)(w => lane_miss(w) && !htw.io.req.ready)
    midas.targetutils.PerfCounter(PopCount(LSU.widthMap(memWidth)(w => miss_busy(w) && hid_translating && hids(w) === hid_req)), "htlb_miss_busy_same", "htlb_miss_busy_same")
    midas.targetutils.PerfCounter(PopCount(LSU.widthMap(memWidth)(w => miss_busy(w) && hid_translating && hids(w) =/= hid_req)), "htlb_miss_busy_other", "htlb_miss_busy_other")
    midas.targetutils.PerfCounter(PopCount(miss_walker_taken), "htlb_miss_walker_taken", "htlb_miss_walker_taken")

    // Collect walk performance numbers
    val walk_cycles = RegInit(0.U(16.W))
    val walk_max    = RegInit(0.U(16.W))
    when(walk_start) {
      walk_cycles := 1.U
    }.elsewhen(!htw.io.req.ready && walk_cycles =/= ~0.U(16.W)) {
      walk_cycles := walk_cycles + 1.U
    }
    when(hid_translating && walk_cycles > walk_max) { walk_max := walk_cycles }

    midas.targetutils.PerfCounter(walk_start, "htlb_walk_start", "htlb_walk_start")
    midas.targetutils.PerfCounter.identity(walk_max, "htlb_walk_lat_max", "htlb_walk_lat_max")

    midas.targetutils.PerfCounter(walk_start && !htw.io.perf.ht0_cache_hit,
      "htlb_walk_ht0_miss", "htlb_walk_ht0_miss")

    if (boomParams.enableHTLBSetCounters) {
      for (s <- 0 until cfg.htCacheCfg.nSets) {
        midas.targetutils.PerfCounter(walk_start && HTLBUtils.hidSplit(walk_hid, cfg.htCacheCfg.idxBits)._2 === s.U, s"htlb_walk_set$s", s"htlb_walk_set$s")
      }
    }
  }
}

/** Collect several handle translation helpers into a single namespace.
 *
 * Many of these should have different homes or modifications made elsewhere to
 * remove the need for these helpers in general. This object is essentially a
 * collection of workarounds.
 */
final object HTLBUtils {
  /** Split a HID. */
  def hidSplit(hid: HID, idx: Int) = Split(hid.id, idx)
}
