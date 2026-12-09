package boom.v3.lsu

import chisel3._
import chisel3.util._

import org.chipsalliance.cde.config.Parameters
import freechips.rocketchip.util.SetAssocLRU

import boom.v3.common._

/** Describes the configuration of an [[HTCache]].
 *
 * @param nSets The number of sets in this cache.
 * @param nWays The number of ways available inside each set. Each way is
 *              identical.
 */
case class HTCacheConfig(
  nSets: Int,
  nWays: Int,
) {
  def idxBits = log2Ceil(nSets)
  def tagBits = Handle.HANDLE_ID_BITS - idxBits

  require(nSets > 0,
    "There must be at least one set for the associative HTCache")
  require(isPow2(nSets),
    s"The HTCache set size must be a power of 2. You requested $nSets")

  require(nWays > 0,
    "[HTCache] There must be at least one way for the associative HTCache")
  require(isPow2(nWays),
    s"[HTCache] Cache way size must be a power of 2. You requested $nWays")
}

final class HTCacheReq extends Bundle {
  /** The HID that is being looked up in the handle cache. */
  val hid = new HID()
  /** A lookup request with no side effects, for the CMD_PROBE command.
   * Probes do not update the replacement state or the "used" bits. */
  val probe = Bool()
}

final class HTCacheResp(cfg: HTCacheConfig)(implicit p: Parameters)
  extends BoomBundle {
  /** Is the HID looked-up actually a handle fault?
   *
   * If the handle fault was raised by the [[HTW]] and is stored in the
   * [[HTCache]], when/if software fixes up the handle table, software
   * must also manually invalidate the old HID before attempting to
   * translate that newly-fixed HID again. */
  val handle_fault = Output(Bool())
  /** The way that had a hit. */
  val way = Output(UInt(log2Ceil(cfg.nWays).W))
  /** The hit entry's data. */
  val data = Output(new HTE())
}

final class HTCacheIO(cfg: HTCacheConfig)(implicit p: Parameters)
  extends BoomBundle {
  /** The handle cache lookup that should be performed. */
  val req = Input(Vec(memWidth, Valid(new HTCacheReq)))
  /** Did the lookup request hit in the cache? */
  val resp = Output(Vec(memWidth, Valid(new HTCacheResp(cfg))))

  /** A handle to be inserted into (fill) the [[HTCache]]. */
  val fill = Input(Valid(new HandleTranslation()))
  /** A handle to be removed from (invalidated from) the [[HTCache]]. */
  val inval = Input(Valid(new HandleInvalidation()))
}

/** Handle Table Cache.
 *
 * The handle cache *must* respond in the same cycle as a request comes in.
 *
 * This module is intended to serve as a lookup cache inside of [[HTLB]]s. It is
 * essentially a helper/wrapper module around an inferred cache memory so that
 * the cache lookup structure can be customized independently of the handle
 * walker and the control logic that drives everything.
 */
final class HTCache(cfg: HTCacheConfig)(implicit p: Parameters)
  extends BoomModule()(p) {

  private final class HTCacheEntry extends HTE {
    val fault = Bool()
  }
  private object HTCacheEntry {
    def apply(hte: HTE, fault: Bool) = {
      val e = Wire(new HTCacheEntry)
      e.invalid := hte.invalid
      e.no_read := hte.no_read
      e.no_write := hte.no_write
      e.addr  := hte.addr
      e.fault := fault
      e
    }
  }

  val io = IO(new HTCacheIO(cfg))

  /* NOTE: RegInit is important so that reset signals actually reset the cache
   * structure.
   *
   * XXX: entries is shared between ALL lanes (memWidth)! This will be
   * problematic if the memWidth grows too high because we will end up making
   * a very high-port count memory block! */
  private val entries = RegInit(VecInit.fill(cfg.nSets, cfg.nWays)(
    TaggedCacheEntry(cfg.tagBits, new HTCacheEntry())
  ))

  /* The SetAssocLRU does not handle conditions where nWays <= 1, because it
   * cannot take more than one simultaneous update. It also does
   * not make sense because nWays == 1 is a direct-mapped cache, which does not
   * need to make choices about which way to replace. So we must handle it
   * ourselves. */
  val plru = Option.when(cfg.nWays > 1)(
    new SetAssocLRU(cfg.nSets, cfg.nWays, "plru")
  )

  /* "used" is set on a hit and cleared on a fill. */
  val used = RegInit(VecInit.fill(cfg.nSets, cfg.nWays)(false.B))

  /* Split incoming cache fill command into cache tag & index/set. */
  val (r_tag, r_idx) = HTLBUtils.hidSplit(io.fill.bits.hid, cfg.idxBits)

  /* Split the incoming lookup requests into tag & set for cache lookups. */
  val lookup_hid_tag = io.req.map(r => {
    HTLBUtils.hidSplit(r.bits.hid, cfg.idxBits)._1
  })
  val lookup_hid_set = io.req.map(r => {
    HTLBUtils.hidSplit(r.bits.hid, cfg.idxBits)._2
  })

  // Use PLRU to pick way or first invalid
  val repl_way = plru match {
    case Some(lru) => {
      val valid_entries = VecInit(entries(r_idx).map(_.valid))
      Mux(
        valid_entries.asUInt.andR,
        lru.way(r_idx),
        OHToUInt(PriorityEncoderOH(~valid_entries.asUInt))
      )
    }
    case None => 0.U
  }

  /* Hit Logic (per lane)
   * Hits per lane (memWidth), per set, and per way. Produces a true.B when the
   * HTCache Entry in the specified lane-set-way combination is a hit.
   *
   * Remember that a handle translation that failed in the HTW is kept in the
   * HTCache as a valid translation that is marked as a handle fault. */
  val real_hits = LSU.widthMap(memWidth)(w => {
    // Index into entries cache, selecting the set that was requested, and
    // "return" its ways.
    val set_ways = entries(lookup_hid_set(w))
    // Now look inside each way and see if the lookup HID's tag hits in the set.
    // If hit returns true.B, that way holds that value.
    // This produces a Vec(nSet, Vec(nWay, Bool)) where there is a Bool for
    // every set-times-way.
    val set_hits = VecInit(set_ways.map(io.req(w).valid && _.hit(lookup_hid_tag(w))))
    // Ensure that the lookup logic here did not somehow have multiple hits in
    // the same set, which should be impossible. There must only be zero or one
    // hit per set.
    assert(PopCount(set_hits) <= 1.U,
      "[htcache] Had more than 1 hit inside a cache set! Impossible!")
    set_hits
  })
  val hit_way = LSU.widthMap(memWidth)(w => OHToUInt(real_hits(w).asUInt))

  // Update PLRU on a hit and on a fill. real_hits is one-hot, so use OHToUInt
  // (OH1ToUInt gave way k+1). A fill marks the new entry as recently used, so
  // the next fill in the set does not evict it before the retry. access()
  // applies the updates in order: lane 0, lane 1, ..., then the fill last.
  val plru_hit = LSU.widthMap(memWidth)(w => real_hits(w).asUInt.orR)
  plru.foreach(_.access(
    lookup_hid_set :+ r_idx,
    LSU.widthMap(memWidth)(w => Pipe(plru_hit(w), hit_way(w), 0)) :+ Pipe(io.fill.valid, repl_way, 0)))

  for (w <- 0 until memWidth) {
    val this_lane_hit = real_hits(w).asUInt.orR
    io.resp(w).valid  := this_lane_hit
    io.resp(w).bits.way  := hit_way(w)
    io.resp(w).bits.data := entries(lookup_hid_set(w))(hit_way(w)).data
    io.resp(w).bits.handle_fault := entries(lookup_hid_set(w))(hit_way(w)).data.fault

    /* Mark an entry in the handle cached as "used" when there was a request
     * has a hit.
     *
     * Probe lookups are intended to provide side-band information to the Alaska
     * runtime to make object-placement decisions. It should not affect the
     * tracking of handle usage within the cache.
     *
     * The fill write is last in the source file, so fills win. */
    when(io.req(w).valid && this_lane_hit && !io.req(w).bits.probe) {
      used(lookup_hid_set(w))(OHToUInt(real_hits(w))) := true.B
    }
  }

  /* Insert the handle's translation into the HTCache. */
  when(io.fill.fire) {
    val translation = HTCacheEntry(io.fill.bits.xlation, io.fill.bits.fault)
    // No victim handling needed, just overwrite
    entries(r_idx)(repl_way).insert(r_tag, translation)

    // A newly inserted cache entry has not been "used" yet.
    used(r_idx)(repl_way) := false.B
  }

  /* Invalidation */
  val (e_tag, e_set) = HTLBUtils.hidSplit(io.inval.bits.hid, cfg.idxBits)
  for (e <- entries(e_set)) {
    when(io.inval.valid && !io.inval.bits.all && (e_tag === e.tag)) {
      e.invalidate()
    }
  }

  when(reset.asBool || (io.inval.valid && io.inval.bits.all)) {
    entries.foreach(set => set.foreach(way => way.invalidate()))
  }

  midas.targetutils.PerfCounter(io.fill.valid && !io.fill.bits.fault, "htlb_good_fill", "htlb_good_fill")
  midas.targetutils.PerfCounter(io.fill.valid && io.fill.bits.fault, "htlb_fault_fill", "htlb_fault_fill")
  midas.targetutils.PerfCounter(io.fill.valid && entries(r_idx)(repl_way).valid,
    "htlb_evict_valid", "htlb_evict_valid")
  midas.targetutils.PerfCounter(io.fill.valid && entries(r_idx)(repl_way).valid && !used(r_idx)(repl_way),
    "htlb_evict_unused", "htlb_evict_unused")

  val timeline = new TimelineTracker()

  for (s <- 0 until cfg.nSets) {
    for (w <- 0 until cfg.nWays) {
      val e = entries(s)(w)
      timeline.trackState(s"htlb.s${s}w${w}", "invalid", !e.valid, e.tag)
    }
  }
}
