package trapezoid

import org.scalatest.funsuite.AnyFunSuite
import spinal.core.sim._
import scala.util.Random

class PairPipelineSpec extends AnyFunSuite {
  private def sim = SimConfig.withVerilator
    .addSimulatorFlag("-CFLAGS -std=c++14")
    .addSimulatorFlag("-LDFLAGS -std=c++14")

  test("RankPack preserves order and clips writes without clipping the count") {
    sim.compile(new RankPack(8)).doSim { dut =>
      val rng = new Random(41)
      val full = (BigInt(1) << 128) - 1
      for (t <- 0 until 512) {
        val base = t % 129
        val mask = if (t < 129) full else if (t == 129) BigInt(0) else BigInt(128,rng)
        val data = BigInt(1024,rng)
        dut.io.valid #= mask
        dut.io.data #= data
        dut.io.base #= base
        sleep(1)
        val packed = dut.io.packedData.toBigInt
        val active = (0 until 128).filter(mask.testBit)
        assert(dut.io.count.toInt == active.size)
        assert(dut.io.write.toBigInt == ((((BigInt(1) << active.size) - 1) << base) & full))
        for ((src,i) <- active.zipWithIndex if base+i < 128)
          assert(((packed >> (8*(base+i))) & 255) == ((data >> (8*src)) & 255))
      }
    }
  }

  test("PairReduce keeps three elastic stages across long segments, stalls and INT8 extrema") {
    val cfg = UnifiedEndToEndRtlConfig("medium").core
    sim.compile(new PairReduce(cfg)).doSim { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.input.valid #= false
      dut.io.output.ready #= false
      dut.clockDomain.waitSampling(8)
      val rng = new Random(231)
      val commands = Vector.tabulate(600) { t =>
        val n = if (t < 4) 128 else rng.nextInt(129)
        val ids = t match {
          case 0 | 1 => Vector.fill(128)(15)
          case 2 => Vector.tabulate(128)(_ / 8)
          case 3 => Vector.fill(2)(1) ++ Vector.fill(123)(6) ++ Vector.fill(3)(9)
          case _ => Vector.fill(n)(rng.nextInt(16)).sorted
        }
        ids.map(i => i -> (if (t == 0) 16384 else if (t == 1) -16256
          else (rng.nextInt(256)-128)*(rng.nextInt(256)-128)))
      }
      var sent, received, cycle = 0
      var driven = -1
      val x = dut.io.input.payload
      x.mode #= TrapezoidDataflow.TrIp
      x.overflow #= false
      while (received < commands.size && cycle < 3000) {
        dut.io.output.ready #= (cycle < 12 || rng.nextBoolean())
        dut.io.input.valid #= sent < commands.size
        if (sent < commands.size && driven != sent) {
          driven = sent
          val entries = commands(sent)
          x.responseTag #= sent % 16
          x.effectualMacs #= entries.size
          for (i <- 0 until 128) {
            val (pair, product) = entries.lift(i).getOrElse((15, 0))
            x.laneValid(i) #= i < entries.size
            x.laneAFiber(i) #= pair / 4
            x.laneBFiber(i) #= pair % 4
            x.product(i) #= product
          }
        }
        sleep(1)
        if (cycle < 12) assert(dut.io.output.valid.toBoolean == (cycle >= 3))
        if (sent < commands.size && dut.io.input.ready.toBoolean) sent += 1
        if (dut.io.output.valid.toBoolean) {
          val r = dut.io.output.payload
          val terms = commands(received)
          val expected = terms.groupBy(_._1).toVector.sortBy(_._1)
          assert(r.responseTag.toInt == received % 16 && r.effectualMacs.toInt == terms.size)
          for (i <- 0 until 16) {
            assert(r.laneValid(i).toBoolean == (i < expected.size))
            if (i < expected.size) {
              val (pair, products) = expected(i)
              assert(r.laneAFiber(i).toInt * 4 + r.laneBFiber(i).toInt == pair)
              assert(r.product(i).toLong == products.map(_._2).sum, s"command $received, pair $pair")
            }
          }
          if (dut.io.output.ready.toBoolean) received += 1
        }
        dut.clockDomain.waitSampling()
        cycle += 1
      }
      assert(received == commands.size)
    }
  }
}
