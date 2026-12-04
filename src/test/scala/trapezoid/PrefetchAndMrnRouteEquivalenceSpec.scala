package trapezoid

import org.scalatest.funsuite.AnyFunSuite
import spinal.core._
import spinal.core.sim._
import spinal.lib._
import scala.util.Random

class PrefetchAndMrnRouteEquivalenceSpec extends AnyFunSuite {
  private def simConfig = SimConfig.withVerilator
    .addSimulatorFlag("-CFLAGS -std=c++14")
    .addSimulatorFlag("-LDFLAGS -std=c++14")

  test("merged prefetch RAM preserves bank/group mapping read latency hold and collisions") {
    for (depth <- Seq(32, 6)) {
      val banks = 4
      val slotWidth = log2Up(banks * depth)
      class ComparedRam extends Component {
        val io = new Bundle {
          val readEnable = in Bool()
          val readGroup = in Bool()
          val readSlot = in UInt(slotWidth bits)
          val writeEnable = in Bool()
          val writeGroup = in Bool()
          val writeSlot = in UInt(slotWidth bits)
          val writeData = in Bits(128 bits)
          val reference = out Bits(128 bits)
          val merged = out Bits(128 bits)
        }
        val merged = new TrGtPrefetchLineRam(128, banks, depth)
        merged.io.readEnable := io.readEnable
        merged.io.readGroup := io.readGroup
        merged.io.readSlot := io.readSlot
        merged.io.writeEnable := io.writeEnable
        merged.io.writeGroup := io.writeGroup
        merged.io.writeSlot := io.writeSlot
        merged.io.writeData := io.writeData
        io.merged := merged.io.readData
        val readGroup = RegNextWhen(io.readGroup, io.readEnable) init False
        val readBank = RegNextWhen(io.readSlot >> log2Up(depth), io.readEnable) init 0
        val oldOutputs = for (group <- 0 until 2; bank <- 0 until banks) yield {
          val memory = Mem(Bits(128 bits), depth)
          val writing = io.writeEnable && io.writeGroup === (if (group == 1) True else False) &&
            (io.writeSlot >> log2Up(depth)) === bank
          memory.write(io.writeSlot(log2Up(depth) - 1 downto 0), io.writeData, writing)
          memory.readSync(io.readSlot(log2Up(depth) - 1 downto 0),
            io.readEnable && io.readGroup === (if (group == 1) True else False) &&
              (io.readSlot >> log2Up(depth)) === bank)
        }
        io.reference := MuxOH.or((for (group <- 0 until 2; bank <- 0 until banks)
          yield readGroup === (if (group == 1) True else False) && readBank === bank).toIndexedSeq,
          oldOutputs)
      }
      simConfig.compile(new ComparedRam).doSim { dut =>
        dut.clockDomain.forkStimulus(10)
        dut.io.readEnable #= false
        dut.io.writeEnable #= false
        dut.io.readGroup #= false
        dut.io.writeGroup #= false
        dut.io.readSlot #= 0
        dut.io.writeSlot #= 0
        dut.io.writeData #= 0
        dut.clockDomain.waitSampling(5)
        val random = new Random(9700 + depth)
        val locations = (for (group <- 0 until 2; bank <- 0 until banks; word <- 0 until depth)
          yield (group, (bank << log2Up(depth)) | word)).toVector
        val model = scala.collection.mutable.Map.empty[(Int, Int), BigInt]
        for (location <- locations) {
          val data = BigInt(128, random)
          dut.io.writeEnable #= true
          dut.io.writeGroup #= (location._1 == 1)
          dut.io.writeSlot #= location._2
          dut.io.writeData #= data
          dut.clockDomain.waitSampling()
          model(location) = data
        }
        var expected = BigInt(0)
        var haveRead = false
        for (cycle <- 0 until 4096) {
          val read = cycle < locations.size || random.nextBoolean()
          val readLocation = locations(cycle % locations.size)
          val write = cycle % 4 != 0
          val writeLocation = if (cycle % 7 == 0) readLocation else locations(random.nextInt(locations.size))
          val data = BigInt(128, random)
          dut.io.readEnable #= read
          dut.io.readGroup #= (readLocation._1 == 1)
          dut.io.readSlot #= readLocation._2
          dut.io.writeEnable #= write
          dut.io.writeGroup #= (writeLocation._1 == 1)
          dut.io.writeSlot #= writeLocation._2
          dut.io.writeData #= data
          if (read) { expected = model(readLocation); haveRead = true }
          if (write) model(writeLocation) = data
          dut.clockDomain.waitSampling()
          sleep(1)
          if (haveRead) {
            assert(dut.io.merged.toBigInt == expected, s"depth=$depth cycle=$cycle")
            assert(dut.io.reference.toBigInt == expected, s"reference depth=$depth cycle=$cycle")
          }
        }
      }
    }
  }

  test("half-width MRN route matches zero-fill shift for every shift and payload field") {
    val cfg = UnifiedEndToEndRtlConfig("small").core
    for (capacity <- Seq(1, 2, 4, 8, 64)) {
      class RouteHarness extends Component {
        val io = new Bundle {
          val entries = in Vec(PERowReducedProduct(cfg), capacity)
          val shift = in UInt(log2Up(2 * capacity) bits)
          val dropHead = in Bool()
          val result = out Vec(PERowReducedProduct(cfg), 2 * capacity)
        }
        val routed = MrnRightChildRoute(cfg, io.entries.toSeq, io.shift, io.dropHead)
        for (position <- 0 until 2 * capacity) io.result(position) := routed(position)
      }
      simConfig.compile(new RouteHarness).doSim { dut =>
        val random = new Random(9700 + capacity)
        for (sample <- 0 until 8) {
          val values = Vector.fill(capacity)(BigInt(32, random) - (BigInt(1) << 31))
          val rows = Vector.fill(capacity)(random.nextInt(256))
          val columns = Vector.fill(capacity)(random.nextInt(256))
          for (index <- 0 until capacity) {
            dut.io.entries(index).valid #= (index % 3 != sample % 3)
            dut.io.entries(index).segmentStart #= random.nextBoolean()
            dut.io.entries(index).row #= rows(index)
            dut.io.entries(index).column #= columns(index)
            dut.io.entries(index).destinationBank #= (index % cfg.localBanks)
            dut.io.entries(index).destinationWordOffset #= (index % cfg.localWordsPerBank)
            dut.io.entries(index).value #= values(index)
          }
          for (drop <- Seq(false, true); shift <- 0 until 2 * capacity) {
            dut.io.dropHead #= drop
            dut.io.shift #= shift
            sleep(1)
            for (position <- 0 until 2 * capacity) {
              val source = position + shift - capacity
              val reachable = source >= 0 && source < capacity
              val result = dut.io.result(position)
              assert(result.valid.toBoolean == (reachable && source % 3 != sample % 3 && !(drop && source == 0)))
              assert(result.row.toInt == (if (reachable) rows(source) else 0))
              assert(result.column.toInt == (if (reachable) columns(source) else 0))
              assert(result.destinationBank.toInt == (if (reachable) source % cfg.localBanks else 0))
              assert(result.destinationWordOffset.toInt == (if (reachable) source % cfg.localWordsPerBank else 0))
              assert(result.value.toBigInt == (if (reachable) values(source) else BigInt(0)))
            }
          }
        }
      }
    }
  }
}
