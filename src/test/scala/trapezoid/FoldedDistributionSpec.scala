package trapezoid

import org.scalatest.funsuite.AnyFunSuite
import spinal.core.sim._
import scala.util.Random

class FoldedDistributionSpec extends AnyFunSuite {
  private val cfg = UnifiedEndToEndRtlConfig("medium").core
  private def sim = SimConfig.withVerilator
    .addSimulatorFlag("-CFLAGS -std=c++14")
    .addSimulatorFlag("-LDFLAGS -std=c++14")

  test("128-lane fabric holds data and all return selects on stalls") {
    sim.compile(new BenesDistributionFabric(cfg)).doSim { dut =>
      val rng = new Random(1764)
      // Independent three-part recursive layout: first, two children, last.
      def route(xs: Vector[Int], bits: BigInt): Vector[Int] = {
        val n = xs.size
        val half = n / 2
        def select(i: Int) = if (bits.testBit(i)) 1 else 0
        val first = Vector.tabulate(n)(i => xs((i & ~1) + select(i)))
        if (n == 2) first else {
          val size = half * (2 * Integer.numberOfTrailingZeros(half) - 1)
          val upper = route(Vector.tabulate(half)(i => first(2*i)), bits >> n)
          val lower = route(Vector.tabulate(half)(i => first(2*i+1)), bits >> (n + size))
          Vector.tabulate(n)(i =>
            if (select(n + 2*size + i) == 1) lower(i/2) else upper(i/2))
        }
      }
      dut.clockDomain.forkStimulus(10)
      dut.io.advance #= false
      dut.clockDomain.waitSampling(6)
      var first, second = Option.empty[Vector[Int]]
      for (cycle <- 0 until 256) {
        val xs = Vector.fill(128)(rng.nextInt(512))
        val controls = BigInt(1664, rng)
        val advance = rng.nextInt(4) != 0
        for (i <- xs.indices) dut.io.sources(i) #= xs(i)
        dut.io.controls #= controls
        dut.io.advance #= advance
        dut.clockDomain.waitSampling()
        sleep(1)
        if (advance) {
          second = first
          first = Some(route(xs, controls))
        }
        second.foreach(expected =>
          for (i <- xs.indices) assert(dut.io.outputs(i).toInt == expected(i), s"$cycle lane $i"))
      }
    }
  }

  for ((paired, matched, timingCuts) <- Seq((false, false, false), (true, false, false),
      (true, true, false), (true, true, true)))
    test(s"128-lane folded MFIU holds routes and counts overflow (paired=$paired, matched=$matched, timingCuts=$timingCuts)") {
    sim.compile(new MultiFiberIntersection(cfg.copy(pairScanMfiu = paired,
      packMatchedOperands = matched, timingCuts = timingCuts))).doSim { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.run #= false
      dut.io.consume #= false
      dut.clockDomain.waitSampling(6)
      val rng = new Random(76)
      val full = (BigInt(1) << 128) - 1
      def spread(i: Int) = (i & 7) | ((i & 24) << 2) | ((i & 96) >> 2)
      def value(fiber: Int, index: Int) = ((31 * fiber + 17 * index) & 255) - 128
      for (t <- 0 until (if (paired) 400 else 64)) {
        val enabled = t % 16
        def masks = Vector.fill(4)(if (t >= 48 && t < 64) full
          else if (t >= 64) BigInt(128,rng) & BigInt(128,rng) & BigInt(128,rng) & BigInt(128,rng)
          else BigInt(128,rng) & BigInt(128,rng))
        val a = masks.zipWithIndex.map { case (m,i) => if ((enabled & (1<<i)) != 0) m else BigInt(0) }
        val b = masks.zipWithIndex.map { case (mask, index) =>
          if (matched && t % 7 == 0 && index == 1) BigInt(0) else mask
        }
        for (i <- 0 until 4) {
          dut.io.aValid(i) #= a(i).signum != 0
          dut.io.aMask(i) #= (if (a(i) == 0) full else a(i))
          dut.io.bValid(i) #= b(i).signum != 0
          dut.io.bMask(i) #= (if (b(i) == 0) full else b(i))
          for (k <- 0 until 128) {
            dut.io.aValues(i)(k) #= value(i, k)
            dut.io.bValues(i)(k) #= value(i + 4, k)
          }
        }
        def sources(ms: Vector[BigInt], others: Vector[BigInt]) = {
          val union = others.reduce(_ | _)
          (for (i <- ms.indices; k <- 0 until 128 if ms(i).testBit(k) && union.testBit(k))
            yield (i,k)).zipWithIndex.toMap
        }
        val as = sources(a,b)
        val bs = sources(b,a)
        val expected = for (i <- a.indices; j <- b.indices; k <- 0 until 128
          if a(i).testBit(k) && b(j).testBit(k)) yield (i,j,k)
        dut.io.run #= true
        val routeSteps = a.map(m => (b.count(n => (m & n) != 0) + 1) / 2).sum
        val pairCount = expected.map(entry => (entry._1, entry._2)).distinct.size
        val steps = if (matched) math.max(1, pairCount + (if (timingCuts) 1 else 0))
          else if (!paired) math.max(1, a.count(_ != 0))
          else Seq(1, routeSteps, as.keys.map(_._1).toSet.size, bs.keys.map(_._1).toSet.size).max
        for (step <- 0 until steps) {
          if (matched && step == 1) {
            val count = dut.io.count.toInt
            dut.io.run #= false
            dut.clockDomain.waitSampling(2)
            sleep(1)
            assert(dut.io.count.toInt == count)
            dut.io.run #= true
          }
          assert(!dut.io.complete.toBoolean)
          dut.clockDomain.waitSampling()
          sleep(1)
        }
        for (_ <- 0 to t % 3) {
          assert(dut.io.complete.toBoolean)
          assert(dut.io.count.toInt == expected.length)
          assert(dut.io.overflow.toBoolean == (expected.length > 128))
          def validMask(size: Int) = (0 until math.min(size,128)).foldLeft(BigInt(0))((m,i) => m.setBit(spread(i)))
          assert(dut.io.aSourceValid.toBigInt == validMask(if (matched) expected.size else as.size))
          assert(dut.io.bSourceValid.toBigInt == validMask(if (matched) expected.size else bs.size))
          for (lane <- 0 until 128) {
            val r = dut.io.routes(lane)
            assert(r.valid.toBoolean == (lane < expected.size))
            if (lane < expected.size) {
              val (i,j,k) = expected(lane)
              assert(r.aFiber.toInt == i && r.bFiber.toInt == j)
              assert(r.aSourceIndex.toInt == spread(if (matched) lane else as((i,k))))
              assert(r.bSourceIndex.toInt == spread(if (matched) lane else bs((j,k))))
              if (matched || expected.size <= 128) {
                val lower = (BigInt(1) << k) - 1
                assert(dut.io.aSources(r.aSourceIndex.toInt).toInt == value(i, (a(i) & lower).bitCount))
                assert(dut.io.bSources(r.bSourceIndex.toInt).toInt == value(j + 4, (b(j) & lower).bitCount))
              }
            }
          }
          dut.clockDomain.waitSampling()
          sleep(1)
        }
        dut.io.consume #= true
        dut.clockDomain.waitSampling()
        sleep(1)
        dut.io.consume #= false
      }
    }
  }
}
