package trapezoid

import spinal.core._
import spinal.lib._

/** Balanced up/down scan. Prefixes are exclusive and include base. */
private[trapezoid] object RankPrefix {
  def apply(valid: Bits, base: UInt): Vector[UInt] = {
    val width = base.getWidth
    def visit(start: Int, size: Int, offset: UInt): (UInt, Vector[UInt]) = {
      if (size == 1) return (valid(start).asUInt, Vector(offset))
      val half = size / 2
      val (left, a) = visit(start, half, offset)
      val mid = UInt(width bits)
      mid := offset + left.resize(width)
      val (right, b) = visit(start + half, half, mid)
      val total = UInt(log2Up(size + 1) bits)
      total := left +^ right
      (total, a ++ b)
    }
    visit(0, valid.getWidth, base)._2
  }
}

/** Stable write into [base, lanes). Low bits of the output address are
  * resolved first. Within a 2*h block the two children each supply at
  * most h consecutive addresses. For an occupied output residue the
  * right child wins iff (residue - midpoint) mod (2*h) is below h.
  * Opposite residues therefore share one switch select. */
class RankPack(wordWidth: Int, lanes: Int = 128) extends Component {
  require(lanes >= 2 && (lanes & (lanes - 1)) == 0)
  private val levels = log2Up(lanes)
  val io = new Bundle {
    val valid = in Bits(lanes bits)
    val data = in Bits(lanes * wordWidth bits)
    val base = in UInt(levels + 1 bits)
    val write = out Bits(lanes bits)
    val packedData = out Bits(lanes * wordWidth bits)
    val count = out UInt(levels + 1 bits)
  }
  val ranks = RankPrefix(io.valid, io.base)
  val end = ranks.last +^ io.valid.msb.asUInt.resize(levels + 1)
  io.count := ranks.last - io.base + io.valid.msb.asUInt.resize(levels + 1)
  for (i <- 0 until lanes) io.write(i) := io.base <= i && end > i

  private var data = io.data.subdivideIn(wordWidth bits).toVector
  for (level <- 0 until levels) {
    val half = 1 << level
    val next = Vector.fill(lanes)(Bits(wordWidth bits))
    for (block <- 0 until lanes by 2 * half; i <- 0 until half) {
      val mid = ranks(block + half)
      val swap = Bool()
      swap := (if (i == half - 1) !mid(level)
        else mid(level) === (mid(level - 1 downto 0) > i))
      val lo = block + i
      val hi = lo + half
      next(lo) := Mux(swap, data(hi), data(lo))
      next(hi) := Mux(swap, data(lo), data(hi))
    }
    data = next
  }
  io.packedData := data.asBits
}
