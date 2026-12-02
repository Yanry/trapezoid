package trapezoid

import org.scalatest.funsuite.AnyFunSuite
import spinal.core._
import spinal.core.sim._
import spinal.lib._

import scala.util.Random

class PERowCommandFifoSpec extends AnyFunSuite {
  test("mode union preserves full FIFO handshakes and selected payload under mixed modes reset and stalls") {
    val cfg = UnifiedEndToEndRtlConfig("small").core
    class ComparedFifos extends Component {
      private val commandWidth = PERowCommand(cfg).getBitsWidth
      val io = new Bundle {
        val pushValid = in Bool()
        val pushBits = in Bits(commandWidth bits)
        val popReady = in Bool()
        val referenceReady = out Bool()
        val packedReady = out Bool()
        val referenceValid = out Bool()
        val packedValid = out Bool()
        val reference = out(PERowCommand(cfg))
        val packed = out(PERowCommand(cfg))
      }
      val referenceFifo = new StreamFifoLowLatency(
        PERowCommand(cfg), depth = 4, latency = 1, useVec = false)
      val packedFifo = new PERowCommandFifo(cfg)
      referenceFifo.io.push.valid := io.pushValid
      referenceFifo.io.push.payload.assignFromBits(io.pushBits)
      packedFifo.io.push.valid := io.pushValid
      packedFifo.io.push.payload.assignFromBits(io.pushBits)
      referenceFifo.io.pop.ready := io.popReady
      packedFifo.io.pop.ready := io.popReady
      io.referenceReady := referenceFifo.io.push.ready
      io.packedReady := packedFifo.io.push.ready
      io.referenceValid := referenceFifo.io.pop.valid
      io.packedValid := packedFifo.io.pop.valid
      io.reference := referenceFifo.io.pop.payload
      io.packed := packedFifo.io.pop.payload
      require(commandWidth == 847)
      require(StoredPERowCommand(cfg).getBitsWidth == 523)
    }
    SimConfig.withVerilator.addSimulatorFlag("-CFLAGS -std=c++14")
      .addSimulatorFlag("-LDFLAGS -std=c++14")
      .compile(new ComparedFifos).doSim { dut =>
        dut.clockDomain.forkStimulus(10)
        dut.io.pushValid #= false
        dut.io.popReady #= false
        dut.io.pushBits #= 0
        dut.clockDomain.waitSampling(10)
        val random = new Random(0x92a4)
        var pending: Option[BigInt] = None
        var accepted = 0
        var received = 0
        val modes = scala.collection.mutable.Set.empty[Int]
        for (cycle <- 0 until 6000) {
          if (cycle == 2500) {
            dut.io.pushValid #= false
            dut.io.popReady #= false
            dut.clockDomain.assertReset()
            sleep(25)
            dut.clockDomain.deassertReset()
            dut.clockDomain.waitSampling(2)
            pending = None
          }
          if (pending.isEmpty && cycle < 5900 && random.nextInt(5) != 0) {
            pending = Some(BigInt(dut.io.pushBits.getWidth, random))
          }
          dut.io.pushValid #= pending.nonEmpty
          dut.io.pushBits #= pending.getOrElse(BigInt(0))
          dut.io.popReady #= (cycle >= 5900 ||
            (cycle % 73 >= 16 && random.nextBoolean()))
          sleep(1)
          assert(dut.io.referenceReady.toBoolean == dut.io.packedReady.toBoolean)
          assert(dut.io.referenceValid.toBoolean == dut.io.packedValid.toBoolean)
          if (dut.io.packedValid.toBoolean) {
            val a = dut.io.reference
            val b = dut.io.packed
            assert(a.mode.toBigInt == b.mode.toBigInt)
            assert(a.endOfTile.toBoolean == b.endOfTile.toBoolean)
            assert(a.responseTag.toInt == b.responseTag.toInt)
            val ip = a.mode.toEnum == TrapezoidDataflow.DenseIp ||
              a.mode.toEnum == TrapezoidDataflow.TrIp
            val aFields = (if (ip) a.trip else a.gustavson).flatten
            val bFields = (if (ip) b.trip else b.gustavson).flatten
            assert(aFields.map(_.toBigInt) == bFields.map(_.toBigInt))
            if (dut.io.popReady.toBoolean) {
              received += 1
              modes += a.mode.toBigInt.toInt
            }
          }
          if (dut.io.pushValid.toBoolean && dut.io.packedReady.toBoolean) {
            pending = None
            accepted += 1
          }
          dut.clockDomain.waitSampling()
        }
        assert(accepted > 1000 && received > 1000)
        assert(modes.size == 4)
        assert(!dut.io.packedValid.toBoolean)
      }
  }
}
