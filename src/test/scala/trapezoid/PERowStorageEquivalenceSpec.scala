package trapezoid

import org.scalatest.funsuite.AnyFunSuite
import spinal.core._
import spinal.core.sim._

import scala.util.Random

class PERowStorageEquivalenceSpec extends AnyFunSuite {
  test("full PE response timing is independent of the inactive command branch and DSP hint") {
    val cfg = UnifiedEndToEndRtlConfig("small").core.copy(peRows = 1)
    class ComparedRows extends Component {
      val io = new Bundle {
        val valid = in Bool()
        val command = in Bits(PERowCommand(cfg).getBitsWidth bits)
        val ready = out Bits(2 bits)
        val resultReady = in Bool()
        val resultValid = out Bits(2 bits)
        val results = out Vec(Bits(PERowResponse(cfg).getBitsWidth bits), 2)
      }
      val rows = Seq(new TrapezoidPERow(cfg, shareCommandStorage = false),
        new TrapezoidPERow(cfg.copy(preferDspMultipliers = true)))
      for ((row, index) <- rows.zipWithIndex) {
        row.io.command.valid := io.valid
        row.io.command.payload.assignFromBits(io.command)
        io.ready(index) := row.io.command.ready
        row.io.response.ready := io.resultReady
        io.resultValid(index) := row.io.response.valid
        io.results(index) := row.io.response.payload.asBits
        TrapezoidPERowComponent.tieOffTemporalMrn(row, cfg)
      }
    }
    SimConfig.withVerilator.addSimulatorFlag("-CFLAGS -std=c++14")
      .addSimulatorFlag("-LDFLAGS -std=c++14")
      .compile(new ComparedRows).doSim { dut =>
        dut.clockDomain.forkStimulus(10)
        dut.io.valid #= false
        dut.io.command #= 0
        dut.io.resultReady #= false
        dut.clockDomain.waitSampling(10)
        val random = new Random(0x92523)
        var pending: Option[BigInt] = None
        var sent = 0
        var received = 0
        var cycle = 0
        while (received < 128 && cycle < 30000) {
          if (pending.isEmpty && sent < 128) {
            // Both operand branches contain arbitrary bits, with alternating modes.
            pending = Some((BigInt(dut.io.command.getWidth, random) >> 2 << 2) | BigInt(sent % 4))
          }
          dut.io.valid #= pending.nonEmpty
          dut.io.command #= pending.getOrElse(BigInt(0))
          dut.io.resultReady #= (cycle % 23 >= 11)
          sleep(1)
          assert(dut.io.ready.toInt == 0 || dut.io.ready.toInt == 3)
          assert(dut.io.resultValid.toInt == 0 || dut.io.resultValid.toInt == 3)
          if (dut.io.resultValid.toInt == 3) {
            assert(dut.io.results(0).toBigInt == dut.io.results(1).toBigInt)
            if (dut.io.resultReady.toBoolean) received += 1
          }
          if (dut.io.valid.toBoolean && dut.io.ready.toInt == 3) {
            sent += 1
            pending = None
          }
          dut.clockDomain.waitSampling()
          cycle += 1
        }
        assert(sent == 128 && received == 128)
      }
  }
}
