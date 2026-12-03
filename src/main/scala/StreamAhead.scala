package barf

import chisel3._
import chisel3.util._
import org.chipsalliance.cde.config.{Parameters}
import freechips.rocketchip.subsystem.{CacheBlockBytes}
import freechips.rocketchip.util.{PseudoLRU}

/**
 * StreamAhead (struct_memory_system, DSE v2 iter 2): L1D-miss-trained stream prefetching into the L2.
 *
 * Instantiated per DCache client by the tile's TLPrefetcher, it snoops the client's Acquires (physical line
 * addresses) and issues Hint PrefetchReads, so the inclusive L2 fetches a confirmed stream's lines from DRAM ahead of
 * the core. Streams are created and confirmed by demand Acquires only; Acquires from the L1D prefetcher's source ids
 * (snoop.prefetch) may advance a confirmed stream but never create or confirm one. Hints never leave the 4 KiB page
 * the stream is in; a stream moves to the next page on the first access there.
 *
 * Stream table (nStreams entries, fully associative, pseudo-LRU with invalid entries first):
 *   valid, page, head (line offset of the latest access), dir (none / +1 / -1), conf (0-3),
 *   next (signed line offset of the next line to Hint; -1 or nLines when the page is exhausted).
 * Training, one registered snoop per cycle, o = its line offset in its page; the first matching entry wins:
 *   1. confirmed, same page, d = (o - head) * dir in [-window, window]: if d >= 1, head := o, a demand increments
 *      conf (saturating at 3), next := max(next, o + dir) in the stream direction, and min(d, lines Hinted beyond
 *      the old head) count as used; if d <= 0 only the LRU is touched.
 *   2. confirmed, next page in the stream direction, line distance across the page boundary in [1, window]: the
 *      stream moves to that page, head := o, next := o + dir; a demand increments conf.
 *   3. unconfirmed, same page, 1 <= |o - head| <= window, demand only: dir := sign(o - head), conf := 1, head := o,
 *      next := o + dir.
 *   4. no match, demand only: allocate {page, head = o, dir = none, conf = 0}; a confirmed victim counts its lines
 *      Hinted beyond its head as unused.
 * Issue, at most one Hint per cycle. Distance: aggressive conf 1 -> 4, conf >= 2 -> maxDistance; conservative
 *   conf 1 -> none, conf 2 -> 4, conf 3 -> maxDistance. Eligible: confirmed, next inside the page and
 *   (next - head) * dir <= distance. The most recently trained eligible entry goes first, else the lowest index.
 *   On issue next := next + dir (hintReg: issue = entering the one-entry Hint register, which the bus drains).
 * Accuracy throttle: when used + unused reaches `epoch`, switch to conservative if 4 * used < total, to aggressive
 *   if 16 * used >= 7 * total, and clear both. Reset: aggressive.
 */
case class StreamAheadPrefetcherParams(
  nStreams: Int = 16,
  maxDistance: Int = 8,
  window: Int = 4,
  epoch: Int = 64,
  // Timing: a Hint leaves from a one-entry register (at most one every two cycles) and is issued (next advances) when
  // it enters it, so the system bus's valid -> ready round trip ends there instead of in the table update and the
  // accuracy throttle; the throttle counts the lines Hinted before this cycle's Hint
  hintReg: Boolean = true
) extends CanInstantiatePrefetcher {
  def desc() = "StreamAhead L2 Prefetcher"
  def instantiate()(implicit p: Parameters) = Module(new StreamAheadPrefetcher(this)(p))
}

class StreamAheadPrefetcher(params: StreamAheadPrefetcherParams)(implicit p: Parameters) extends AbstractPrefetcher()(p) {
  val blockBytes = p(CacheBlockBytes)
  val lineBits   = log2Ceil(blockBytes)
  val offBits    = 12 - lineBits             // line offset within a 4 KiB page
  val nLines     = 1 << offBits
  val nxBits     = offBits + 2               // signed next line: -1 .. nLines
  val n          = params.nStreams
  val nearDist   = 4 min params.maxDistance  // distance before a stream is fully confirmed
  require(n >= 2 && isPow2(n))
  require(offBits >= 3)
  require(params.window >= 1 && params.window < nLines)
  require(params.maxDistance >= 1 && params.maxDistance < nLines)
  require(params.epoch >= 2 && params.epoch + params.maxDistance + params.window < 256) // 8-bit used/unused counters

  //-------------------------------------------------------------------------------------------------------------
  // Stream table. The page width is inferred from the snoop address, so a Hint's address is exactly as wide.
  val valid = RegInit(VecInit(Seq.fill(n)(false.B)))
  val page  = Seq.fill(n)(Reg(UInt()))
  val head  = Reg(Vec(n, UInt(offBits.W)))
  val dirV  = RegInit(VecInit(Seq.fill(n)(false.B))) // dir != none, i.e. confirmed (conf >= 1)
  val dirN  = Reg(Vec(n, Bool()))                     // dir == -1
  val conf  = RegInit(VecInit(Seq.fill(n)(0.U(2.W))))
  val next  = Reg(Vec(n, SInt(nxBits.W)))
  val plru  = new PseudoLRU(n)
  val lastTrained = RegInit(0.U(log2Ceil(n).W))

  val aggressive = RegInit(true.B)
  val used       = RegInit(0.U(8.W))
  val unused     = RegInit(0.U(8.W))

  def dirS(i: Int): SInt = Mux(dirN(i), (-1).S(2.W), 1.S(2.W))
  def headS(i: Int): SInt = head(i).zext                       // SInt(offBits+1)

  //-------------------------------------------------------------------------------------------------------------
  // Issue: one Hint per cycle from the current table state
  val dist = (0 until n).map { i =>
    Mux(aggressive,
      Mux(conf(i) >= 2.U, params.maxDistance.U, Mux(conf(i) === 1.U, nearDist.U, 0.U)),
      Mux(conf(i) === 3.U, params.maxDistance.U, Mux(conf(i) === 2.U, nearDist.U, 0.U)))
  }
  // (next - head) * dir: lines from the head to the next line to Hint, >= 1 for a confirmed entry
  val ahead_n  = (0 until n).map(i => Mux(dirN(i), headS(i) - next(i), next(i) - headS(i)))
  val eligible = VecInit((0 until n).map { i =>
    valid(i) && dirV(i) && next(i) >= 0.S && next(i) < nLines.S(nxBits.W) &&
    dist(i) =/= 0.U && ahead_n(i) <= dist(i).zext
  })
  val fire_oh = Mux(eligible(lastTrained), UIntToOH(lastTrained, n), PriorityEncoderOH(eligible.asUInt))
  val fire_oh_b = fire_oh.asBools
  val hint_addr = Cat(Mux1H(fire_oh_b, page), Mux1H(fire_oh_b, next.map(x => x(offBits - 1, 0))), 0.U(lineBits.W))
  // the cycle's Hint is issued (next advances): into the Hint register when it is empty (hintReg), else on the bus
  val issue = WireInit(false.B)
  if (params.hintReg) {
    val hq_valid = RegInit(false.B)
    val hq_addr  = Reg(UInt())
    issue := eligible.asUInt.orR && !hq_valid
    when (io.request.fire) { hq_valid := false.B }
    when (issue) {
      hq_valid := true.B
      hq_addr  := hint_addr
    }
    io.request.valid        := hq_valid
    io.request.bits.write   := false.B
    io.request.bits.address := hq_addr
  } else {
    io.request.valid        := eligible.asUInt.orR
    io.request.bits.write   := false.B
    io.request.bits.address := hint_addr
    issue := io.request.fire
  }
  val fired = (0 until n).map(i => issue && fire_oh_b(i))
  // next with this cycle's Hint applied (training below merges on top of it)
  val nextAF = (0 until n).map(i => Mux(fired(i), next(i) + dirS(i), next(i)))
  // lines Hinted beyond the head (after this cycle's Hint; with hintReg before it, off the issue path)
  val hinted = (0 until n).map { i =>
    val nx = if (params.hintReg) next(i) else nextAF(i)
    val d  = Mux(dirN(i), headS(i) - nx, nx - headS(i))
    Mux(d > 1.S, (d - 1.S).asUInt, 0.U)
  }

  //-------------------------------------------------------------------------------------------------------------
  // Training: the snoop is registered once, then matched against the table
  val s_valid  = RegNext(io.snoop.valid, false.B)
  val s_block  = RegEnable(io.snoop.bits.block, io.snoop.valid)
  val s_demand = RegEnable(!io.snoop.bits.prefetch, io.snoop.valid)
  val s_page   = s_block >> offBits
  val s_off    = s_block(offBits - 1, 0)
  val s_pageM1 = s_page - 1.U  // page of an ascending stream that continues into s_page
  val s_pageP1 = s_page + 1.U  // page of a descending stream that continues into s_page

  val absDiff = (0 until n).map(i => Mux(s_off >= head(i), s_off - head(i), head(i) - s_off))
  val moved   = (0 until n).map(i => Mux(dirN(i), s_off < head(i), s_off > head(i))) // d >= 1
  val r1 = (0 until n).map(i => s_valid && valid(i) && dirV(i) && page(i) === s_page && absDiff(i) <= params.window.U)
  val r2 = (0 until n).map { i =>
    val ascDist  = (nLines.U - head(i)) +& s_off
    val descDist = head(i) +& (nLines.U - s_off)
    s_valid && valid(i) && dirV(i) && Mux(dirN(i),
      page(i) === s_pageP1 && descDist <= params.window.U,
      page(i) === s_pageM1 && ascDist  <= params.window.U)
  }
  val r3 = (0 until n).map(i => s_valid && s_demand && valid(i) && !dirV(i) && page(i) === s_page &&
                                absDiff(i) =/= 0.U && absDiff(i) <= params.window.U)
  val hits    = VecInit((0 until n).map(i => r1(i) || r2(i) || r3(i)))
  val any_hit = hits.asUInt.orR
  val hit_oh  = PriorityEncoderOH(hits.asUInt).asBools
  val alloc   = s_valid && s_demand && !any_hit
  val invalid = VecInit(valid.map(!_)).asUInt
  val victim  = Mux(invalid.orR, PriorityEncoder(invalid), plru.way)
  val vic_oh  = UIntToOH(victim, n).asBools

  def satInc(c: UInt): UInt = Mux(c === 3.U, 3.U, c + 1.U)
  def maxS(a: SInt, b: SInt): SInt = Mux(a > b, a, b)
  def minS(a: SInt, b: SInt): SInt = Mux(a < b, a, b)

  for (i <- 0 until n) {
    val o_dir = s_off.zext +& dirS(i)  // o + dir, SInt(nxBits)
    next(i) := nextAF(i)
    when (hit_oh(i) && r1(i)) {
      when (moved(i)) {
        head(i) := s_off
        when (s_demand) { conf(i) := satInc(conf(i)) }
        next(i) := Mux(dirN(i), minS(nextAF(i), o_dir), maxS(nextAF(i), o_dir))
      }
    } .elsewhen (hit_oh(i) && r2(i)) {
      page(i) := s_page
      head(i) := s_off
      next(i) := o_dir
      when (s_demand) { conf(i) := satInc(conf(i)) }
    } .elsewhen (hit_oh(i) && r3(i)) {
      val neg = s_off < head(i)
      dirV(i) := true.B
      dirN(i) := neg
      conf(i) := 1.U
      head(i) := s_off
      next(i) := s_off.zext +& Mux(neg, (-1).S(2.W), 1.S(2.W))
    }
    when (alloc && vic_oh(i)) {
      valid(i) := true.B
      page(i)  := s_page
      head(i)  := s_off
      dirV(i)  := false.B
      conf(i)  := 0.U
      next(i)  := s_off.zext
    }
  }

  val trained = Mux1H(hit_oh, (0 until n).map(i => (r1(i) && moved(i)) || r2(i) || r3(i)))
  when (any_hit && trained) { lastTrained := OHToUInt(hit_oh) }
  when (any_hit) {
    plru.access(OHToUInt(hit_oh))
  } .elsewhen (alloc) {
    plru.access(victim)
  }

  //-------------------------------------------------------------------------------------------------------------
  // Accuracy throttle
  val used_inc   = Mux1H(hit_oh, (0 until n).map(i =>
                     Mux(r1(i) && moved(i), Mux(absDiff(i) < hinted(i), absDiff(i), hinted(i)), 0.U)))
  val unused_inc = Mux(alloc && Mux1H(vic_oh, valid) && Mux1H(vic_oh, dirV), Mux1H(vic_oh, hinted), 0.U)
  val used_n     = used +& Mux(any_hit, used_inc, 0.U)
  val unused_n   = unused +& unused_inc
  val total_n    = used_n +& unused_n
  when (total_n >= params.epoch.U) {
    when ((used_n << 2) < total_n) {
      aggressive := false.B
    } .elsewhen ((used_n << 4) >= total_n * 7.U) {
      aggressive := true.B
    }
    used   := 0.U
    unused := 0.U
  } .otherwise {
    used   := used_n(7, 0)
    unused := unused_n(7, 0)
  }
}
