package trapezoid

import org.scalatest.funsuite.AnyFunSuite
import spinal.core.sim._
import scala.util.Random

class CrossbarDistributionSpec extends AnyFunSuite {
  test("crossbar supports unrestricted multicast masks and signed operands at 4 16 and 128 lanes") {
    for (lanes <- Seq(4, 16, 128)) {
      val cfg = UnifiedEndToEndRtlConfig("small").core.copy(
        macLanes = lanes, fiberWidth = 4, peRows = 1)
      SimConfig.withVerilator
        .addSimulatorFlag("-CFLAGS -std=c++14")
        .addSimulatorFlag("-LDFLAGS -std=c++14")
        .compile(new OperandDistributionNetwork(cfg)).doSim { dut =>
          val random = new Random(0xCB00 + lanes)
          val cycles = if (lanes == 4) 4096 else 1024
          for (cycle <- 0 until cycles) {
            val values = Vector.tabulate(lanes) { source =>
              if (source % 4 == 0) -128 else if (source % 4 == 1) 127
              else random.nextInt(256) - 128
            }
            val sourceMask = if (cycle % 7 == 0) BigInt(0)
              else if (cycle % 7 == 1) (BigInt(1) << lanes) - 1
              else BigInt(lanes, random)
            val laneMask = if (lanes == 4) BigInt(cycle / 256)
              else BigInt(lanes, random)
            // Exhaust all 4^4 source mappings for every four-lane mask.
            val indices = Vector.tabulate(lanes) { lane =>
              if (lanes == 4) (cycle >> (2 * lane)) & 3
              else if (cycle % 3 == 0) cycle % lanes
              else random.nextInt(lanes)
            }
            dut.io.sourceValid #= sourceMask
            dut.io.laneValid #= laneMask
            for (source <- 0 until lanes) dut.io.sources(source) #= values(source)
            for (lane <- 0 until lanes) dut.io.sourceIndex(lane) #= indices(lane)
            sleep(1)
            for (lane <- 0 until lanes) {
              val active = laneMask.testBit(lane) && sourceMask.testBit(indices(lane))
              assert(dut.io.outputs(lane).toInt == (if (active) values(indices(lane)) else 0))
            }
            assert(dut.io.routeError.toBoolean == (0 until lanes).exists { lane =>
              laneMask.testBit(lane) && !sourceMask.testBit(indices(lane))
            })
          }
        }
    }
  }
}
