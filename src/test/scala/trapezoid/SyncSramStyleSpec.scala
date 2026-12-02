package trapezoid

import org.scalatest.funsuite.AnyFunSuite
import spinal.core._
import spinal.core.sim._

import scala.util.Random

class SyncSramStyleSpec extends AnyFunSuite {
  test("cache block RAM has one-cycle old-data reads and holds output with read enable low") {
    class RamPair extends Component {
      val io = new Bundle {
        val writeEnable = in Bool()
        val readEnable = in Bool()
        val writeAddress = in UInt(6 bits)
        val readAddress = in UInt(6 bits)
        val data = in Bits(128 bits)
        val readAuto = out Bits(128 bits)
        val readBlock = out Bits(128 bits)
      }
      val memories = Seq("auto", "block").map(style => new TrapezoidSyncSram(128, 64, style))
      for (ram <- memories) {
        ram.io.write_enable := io.writeEnable
        ram.io.read_enable := io.readEnable
        ram.io.write_address := io.writeAddress
        ram.io.read_address := io.readAddress
        ram.io.write_data := io.data
      }
      io.readAuto := memories(0).io.read_data
      io.readBlock := memories(1).io.read_data
    }
    SimConfig.withVerilator.addSimulatorFlag("-CFLAGS -std=c++14")
      .addSimulatorFlag("-LDFLAGS -std=c++14").compile(new RamPair).doSim { dut =>
        // The SRAM has no reset; this wrapper intentionally has only a clock.
        dut.clockDomain.clockSim #= false
        fork {
          while (true) {
            sleep(5)
            dut.clockDomain.clockSim #= true
            sleep(5)
            dut.clockDomain.clockSim #= false
          }
        }
        dut.io.writeEnable #= false
        dut.io.readEnable #= false
        dut.io.writeAddress #= 0
        dut.io.readAddress #= 0
        dut.io.data #= 0
        dut.clockDomain.waitRisingEdge(10)
        val memory = Array.fill[BigInt](64)(BigInt(0))
        for (address <- 0 until 64) {
          memory(address) = BigInt(address + 1) << 64 | BigInt(64 - address)
          dut.io.writeEnable #= true
          dut.io.writeAddress #= address
          dut.io.data #= memory(address)
          dut.clockDomain.waitRisingEdge()
        }
        val random = new Random(0x92b4)
        var expected: Option[BigInt] = None
        for (cycle <- 0 until 2048) {
          val writeAddress = random.nextInt(64)
          val readAddress = if (cycle % 3 == 0) writeAddress else random.nextInt(64)
          val writeEnable = cycle % 5 != 0
          val readEnable = cycle % 7 >= 2
          val data = BigInt(128, random)
          dut.io.writeEnable #= writeEnable
          dut.io.readEnable #= readEnable
          dut.io.writeAddress #= writeAddress
          dut.io.readAddress #= readAddress
          dut.io.data #= data
          if (readEnable) expected = Some(memory(readAddress))
          if (writeEnable) memory(writeAddress) = data
          dut.clockDomain.waitRisingEdge()
          sleep(1)
          expected.foreach { value =>
            assert(dut.io.readAuto.toBigInt == value)
            assert(dut.io.readBlock.toBigInt == value)
          }
        }
      }
  }
}
