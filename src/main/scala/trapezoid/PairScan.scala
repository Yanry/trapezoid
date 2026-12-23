package trapezoid

import spinal.core._
import spinal.lib._

/** All masks are held by the PE command FIFO through consume. The three
  * cursors advance independently, with no extra cycle between A rows. */
class PairScan extends Component {
  val io = new Bundle {
    val a = in Vec(Bits(128 bits), 4)
    val b = in Vec(Bits(128 bits), 4)
    val run, consume = in Bool()
    val routeA, firstB, secondB, sourceA, sourceB = out Bits(4 bits)
    val step, complete = out Bool()
  }
  val live = Vec(Bits(4 bits), 4)
  for (i <- 0 until 4; j <- 0 until 4)
    live(i)(j) := (io.a(i) & io.b(j)).orR

  val visited = Vec.fill(4)(Reg(Bits(4 bits)) init 0)
  val visitedA, visitedB = Reg(Bits(4 bits)) init 0
  val done = RegInit(False)
  val remaining = Vec((0 until 4).map(i => live(i) & ~visited(i)))
  val rows = remaining.map(_.orR).asBits
  val columns = MuxOH(OHMasking.first(rows), remaining)
  io.routeA := OHMasking.first(rows)
  io.firstB := OHMasking.first(columns)
  io.secondB := OHMasking.first(columns & ~io.firstB)
  val take = io.firstB | io.secondB
  val pendingA = live.map(_.orR).asBits & ~visitedA
  val pendingB = live.reduce(_ | _) & ~visitedB
  io.sourceA := OHMasking.first(pendingA)
  io.sourceB := OHMasking.first(pendingB)
  io.step := io.run && !done
  io.complete := done

  when(io.step) {
    for (i <- 0 until 4) when(io.routeA(i)) { visited(i) := visited(i) | take }
    visitedA := visitedA | io.sourceA
    visitedB := visitedB | io.sourceB
    done := !(rows & ~io.routeA).orR && !(columns & ~take).orR &&
      !(pendingA & ~io.sourceA).orR && !(pendingB & ~io.sourceB).orR
  }
  when(io.consume) {
    visited.foreach(_ := 0)
    visitedA := 0
    visitedB := 0
    done := False
  }
}
