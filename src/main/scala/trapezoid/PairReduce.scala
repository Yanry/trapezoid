package trapezoid

import spinal.core._
import spinal.lib._

object PairReduce {
  def narrow(cfg: TrapezoidConfig): TrapezoidConfig =
    cfg.copy(macLanes = 16, pipelineBenes = false, benesSearchParallelism = 0,
      foldMfiu = false, pairScanMfiu = false, pairReduceMrn = false,
      packMatchedOperands = false, lutMultipliersPerRow = 0)
}

/** Three elastic stages before the 16-lane shared tree. IP MACs form a
  * contiguous valid prefix ordered by (A slot, B slot, K). Only the first
  * segment of each group can extend the preceding group's last segment.
  * Gustavson products bypass all IP arithmetic with identical enables.
  */
class PairReduce(cfg: TrapezoidConfig) extends Component {
  require(cfg.pairReduceMrn)
  private val small = PairReduce.narrow(cfg)
  private val width = 23 // 128 * (-128) * (-128) = +2^21
  val io = new Bundle {
    val input = slave(Stream(PERowMacPayload(cfg)))
    val output = master(Stream(PERowMacPayload(small)))
  }
  val mac = io.input.payload
  val isIp = mac.mode === TrapezoidDataflow.TrIp || mac.mode === TrapezoidDataflow.DenseIp
  val v1, v2, v3 = RegInit(False)
  val en3 = !v3 || io.output.ready
  val en2 = !v2 || en3
  val en1 = !v1 || en2
  io.input.ready := en1
  when(en1) { v1 := io.input.valid }
  when(en2) { v2 := v1 }
  when(en3) { v3 := v2 }
  io.output.valid := v3

  // The sideband carries the tag tables once, never one coordinate per MAC.
  private def align[T <: Data](x: T): T =
    RegNextWhen(RegNextWhen(RegNextWhen(x, en1), en2), en3)
  val result = io.output.payload
  result.mode := align(mac.mode)
  result.endOfTile := align(mac.endOfTile)
  result.responseTag := align(mac.responseTag)
  result.overflow := align(mac.overflow)
  result.selectedColumns := align(mac.selectedColumns)
  result.effectualMacs := align(mac.effectualMacs)
  result.tripATags := align(mac.tripATags)
  result.tripBTags := align(mac.tripBTags)
  result.gustRow := align(mac.gustRow)
  result.gustColumn := align(mac.gustColumn)

  // Brent-Kung inclusive scan. Sorted pair IDs make endpoint equality
  // sufficient to extend a segment across the whole right interval.
  private type Term = (Bits, SInt)
  private def merge(l: Term, r: Term): Term =
    (r._1, Mux(l._1 === r._1, l._2 + r._2, r._2))
  private def prefix(xs: Vector[Term]): Vector[Term] = {
    if (xs.size == 1) return xs
    val odd = prefix(Vector.tabulate(xs.size / 2)(i => merge(xs(2*i), xs(2*i+1))))
    Vector.tabulate(xs.size) { i =>
      if (i == 0) xs.head
      else if (i % 2 == 1) odd(i / 2)
      else merge(odd(i / 2 - 1), xs(i))
    }
  }

  // 1. Local segmented prefixes. No valid lane follows an invalid IP lane.
  val ids = Vector.tabulate(128)(i => mac.laneAFiber(i).asBits ## mac.laneBFiber(i).asBits)
  val local = Vector.tabulate(128)(i => (ids(i), mac.product(i).resize(width)))
    .grouped(16).flatMap(group => prefix(group)).toVector
  val id = ids.map(x => RegNextWhen(x, en1))
  val sums = local.map(x => RegNextWhen(x._2, en1))
  val valid = RegNextWhen(Mux(isIp, mac.laneValid.asBits, B(0, 128 bits)), en1)

  // 2. Propagate through whole groups, then apply one carry per group.
  // A segment spanning several groups has only one global tail.
  val ends = Vector.tabulate(128) { i =>
    if (i == 127) valid(i) else valid(i) && (!valid(i + 1) || id(i) =/= id(i + 1))
  }
  val carries = prefix(Vector.tabulate(8)(g => (id(g*16+15), sums(g*16+15))))
  val merged = Vector.tabulate(8) { g =>
    val start = 16 * g
    val group = sums.slice(start, start + 16)
    if (g == 0) group else {
      val headTail = Vector.tabulate(16)(j => ends(start+j) && id(start+j) === id(start))
      val extension = carries(g-1)._2 + MuxOH(headTail, group)
      val continues = id(start) === id(start-1)
      Vector.tabulate(16)(j => Mux(continues && headTail(j), extension, group(j)))
    }
  }.flatten
  val tails = RegNextWhen(ends.asBits, en2)
  val words = Vector.tabulate(128)(i => RegNextWhen(id(i) ## merged(i).asBits, en2))

  // 3. There are at most 4*4 distinct tails. Preserve slot order even
  // when several different pairs carry identical coordinate tags.
  val pack = new RankPack(width + 4)
  pack.io.base := 0
  pack.io.valid := tails
  pack.io.data := words.asBits
  val packed = pack.io.packedData.subdivideIn(width + 4 bits)
  val outputIp = align(isIp)
  for (i <- 0 until 16) {
    val entry = RegNextWhen(packed(i), en3)
    result.laneAFiber(i) := entry(width+3 downto width+2).asUInt
    result.laneBFiber(i) := entry(width+1 downto width).asUInt
    result.laneValid(i) := Mux(outputIp, RegNextWhen(pack.io.write(i), en3), align(mac.laneValid(i)))
    result.product(i) := Mux(outputIp, entry(width-1 downto 0).asSInt.resize(cfg.accumulatorWidth),
      align(mac.product(i)))
  }
}
