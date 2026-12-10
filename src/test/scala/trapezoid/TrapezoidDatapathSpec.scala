package trapezoid

import org.scalatest.funsuite.AnyFunSuite
import spinal.core._
import spinal.core.sim._
import scala.util.Random

class TrapezoidDatapathSpec extends AnyFunSuite {
  test("exported PE temporal MRN programming and buffer ports add no pipeline or handshake cycles") {
    val core = TrapezoidConfig(dataWidth = 8, accumulatorWidth = 32,
      coordinateWidth = 8, fiberWidth = 4, maxFibers = 2, macLanes = 4,
      cacheLineWords = 4, outputLanes = 4, peRows = 1, localDepthPerBank = 8,
      preferDspMultipliers = true, useBenesDistribution = true)
    val cacheCfg = CacheConfig(wordWidth = 8, wordsPerLine = 8,
      addressWidth = 8, bankCount = 4, setsPerBank = 4, clientCount = 2,
      requestIdWidth = 4, refillChannelCount = 2)
    class ComparedDatapath extends Component {
      val io = new Bundle {
        val commandValid = in Bool()
        val command = in Bits(PERowCommand(core).getBitsWidth bits)
        val resultReady = in Bool()
        val ready = out Bits(2 bits)
        val resultValid = out Bits(2 bits)
        val results = out Vec(Bits(PERowResponse(core).getBitsWidth bits), 2)
        val programValid = in Bool()
        val program = in(SpatialMrnControlWrite(core))
        val temporalValid = in Bits(core.localBanks bits)
        val temporal = in Vec(Bits(DualModeMrnRequest(core).getBitsWidth bits), core.localBanks)
        val temporalReady = in Bits(core.localBanks bits)
        val temporalInputReady = out Vec(Bits(core.localBanks bits), 2)
        val temporalOutputValid = out Vec(Bits(core.localBanks bits), 2)
        val temporalResults = out Vec(Vec(Bits(DualModeMrnResponse(core).getBitsWidth bits), core.localBanks), 2)
        val writeEnable = in Bits(core.localBanks bits)
        val readEnable = in Bits(core.localBanks bits)
        val address = in UInt(core.localAddressWidth bits)
        val data = in Bits(core.localLineWidth bits)
        val mask = in Bits(core.localLineBytes bits)
        val bufferValid = out Vec(Bits(core.localBanks bits), 2)
        val bufferData = out Vec(Vec(Bits(core.localLineWidth bits), core.localBanks), 2)
      }
      val datapath = new TrapezoidDatapath(TrapezoidDatapathConfig(core,
        CacheClusterConfig(cacheCfg, clusterCount = 2)))
      val pe = new TrapezoidPERow(core)
      val storage = new BankedLocalBuffer(core)
      val commands = Seq(datapath.io.commands(0), pe.io.command)
      val responses = Seq(datapath.io.responses(0), pe.io.response)
      val programs = Seq(datapath.io.mrnProgram(0), pe.io.mrnProgram)
      val temporalInputs = Seq(datapath.io.temporalMrnInputs(0), pe.io.temporalMrnInputs)
      val temporalOutputs = Seq(datapath.io.temporalMrnOutputs(0), pe.io.temporalMrnOutputs)
      val buffers = Seq(datapath.io.localBuffers(0), storage.io.bus)
      for (implementation <- 0 until 2) {
        commands(implementation).valid := io.commandValid
        commands(implementation).payload.assignFromBits(io.command)
        responses(implementation).ready := io.resultReady
        io.ready(implementation) := commands(implementation).ready
        io.resultValid(implementation) := responses(implementation).valid
        io.results(implementation) := responses(implementation).payload.asBits
        programs(implementation).valid := io.programValid
        programs(implementation).payload := io.program
        for (bank <- 0 until core.localBanks) {
          temporalInputs(implementation)(bank).valid := io.temporalValid(bank)
          temporalInputs(implementation)(bank).payload.assignFromBits(io.temporal(bank))
          temporalOutputs(implementation)(bank).ready := io.temporalReady(bank)
          io.temporalInputReady(implementation)(bank) := temporalInputs(implementation)(bank).ready
          io.temporalOutputValid(implementation)(bank) := temporalOutputs(implementation)(bank).valid
          io.temporalResults(implementation)(bank) := temporalOutputs(implementation)(bank).payload.asBits
          buffers(implementation).writes(bank).valid := io.writeEnable(bank)
          buffers(implementation).writes(bank).payload.address := io.address
          buffers(implementation).writes(bank).payload.data := io.data
          buffers(implementation).writes(bank).payload.mask := io.mask
          buffers(implementation).readCommands(bank).valid := io.readEnable(bank)
          buffers(implementation).readCommands(bank).payload := io.address
          io.bufferValid(implementation)(bank) := buffers(implementation).readResponses(bank).valid
          io.bufferData(implementation)(bank) := buffers(implementation).readResponses(bank).payload
        }
      }
      datapath.io.cacheClear := False
      for (client <- 0 until cacheCfg.clientCount) {
        datapath.io.cacheRequests(client).valid := False
        datapath.io.cacheRequests(client).payload := CacheReadRequest(cacheCfg).getZero
        datapath.io.cacheResponses(client).ready := True
      }
      for (channel <- 0 until cacheCfg.refillChannelCount) {
        datapath.io.refillRequests(channel).ready := True
        datapath.io.refillResponses(channel).valid := False
        datapath.io.refillResponses(channel).payload := CacheRefillResponse(cacheCfg).getZero
      }
    }
    SimConfig.withVerilator.addSimulatorFlag("-CFLAGS -std=c++14")
      .addSimulatorFlag("-LDFLAGS -std=c++14")
      .compile(new ComparedDatapath).doSim { dut =>
        dut.clockDomain.forkStimulus(10)
        dut.io.commandValid #= false
        dut.io.command #= 0
        dut.io.resultReady #= false
        dut.io.programValid #= false
        dut.io.temporalValid #= 0
        dut.io.temporalReady #= 0
        dut.io.writeEnable #= 0
        dut.io.readEnable #= 0
        dut.io.address #= 0
        dut.io.mask #= 0
        dut.io.data #= 0
        for (bank <- 0 until core.localBanks) dut.io.temporal(bank) #= 0
        dut.clockDomain.waitSampling(10)
        // Payload SRAM has no reset: define every byte before comparing
        // random masked writes and reads in two independently initialized RAMs.
        dut.io.writeEnable #= 15
        dut.io.mask #= ((BigInt(1) << core.localLineBytes) - 1)
        for (address <- 0 until core.localDepthPerBank) {
          dut.io.address #= address
          dut.clockDomain.waitSampling()
        }
        dut.io.writeEnable #= 0
        val random = new Random(0xDA7A)
        var pending: Option[BigInt] = None
        val temporalPending = Array.fill[Option[BigInt]](core.localBanks)(None)
        var accepted = 0
        var retired = 0
        var temporalCount = 0
        for (cycle <- 0 until 6000) {
          if (cycle == 3000) {
            dut.clockDomain.assertReset()
            dut.clockDomain.waitRisingEdge(3)
            dut.clockDomain.deassertReset()
          }
          if (pending.isEmpty && random.nextBoolean()) pending = Some(BigInt(dut.io.command.getWidth, random))
          dut.io.commandValid #= pending.nonEmpty
          dut.io.command #= pending.getOrElse(BigInt(0))
          dut.io.resultReady #= (cycle % 37 >= 13)
          for (bank <- 0 until core.localBanks) {
            if (temporalPending(bank).isEmpty && cycle % 17 == bank)
              temporalPending(bank) = Some(BigInt(dut.io.temporal(bank).getWidth, random))
            dut.io.temporal(bank) #= temporalPending(bank).getOrElse(BigInt(0))
          }
          dut.io.temporalValid #= temporalPending.zipWithIndex.foldLeft(BigInt(0)) {
            case (bits, (value, bank)) => if (value.nonEmpty) bits.setBit(bank) else bits
          }
          dut.io.temporalReady #= (if (cycle % 29 >= 12) 15 else 0)
          dut.io.programValid #= (cycle % 101 == 0)
          dut.io.program.profile #= SpatialMrnProfile.IpReduction
          dut.io.program.level #= 0
          dut.io.program.node #= 0
          dut.io.program.mode #= SpatialMrnNodeMode.IpReduce
          dut.io.program.reduceOnEqual #= true
          dut.io.program.checkOrdered #= false
          dut.io.program.subtreeBase #= 0
          dut.io.program.subtreeLength #= 2
          dut.io.program.routeMode #= 0
          dut.io.program.routeShift #= 0
          dut.io.program.temporalEnable #= true
          dut.io.program.temporalOwner #= 0
          dut.io.writeEnable #= random.nextInt(16)
          dut.io.readEnable #= random.nextInt(16)
          dut.io.address #= random.nextInt(core.localDepthPerBank)
          dut.io.data #= BigInt(core.localLineWidth, random)
          dut.io.mask #= BigInt(core.localLineBytes, random)
          sleep(1)
          assert(dut.io.ready.toInt == 0 || dut.io.ready.toInt == 3)
          assert(dut.io.resultValid.toInt == 0 || dut.io.resultValid.toInt == 3)
          if (dut.io.resultValid.toInt == 3) {
            assert(dut.io.results(0).toBigInt == dut.io.results(1).toBigInt)
            if (dut.io.resultReady.toBoolean) retired += 1
          }
          if (pending.nonEmpty && dut.io.ready.toInt == 3) { pending = None; accepted += 1 }
          assert(dut.io.temporalInputReady(0).toBigInt == dut.io.temporalInputReady(1).toBigInt)
          assert(dut.io.temporalOutputValid(0).toBigInt == dut.io.temporalOutputValid(1).toBigInt)
          assert(dut.io.bufferValid(0).toBigInt == dut.io.bufferValid(1).toBigInt)
          for (bank <- 0 until core.localBanks) {
            if (dut.io.temporalOutputValid(0).toBigInt.testBit(bank)) {
              assert(dut.io.temporalResults(0)(bank).toBigInt == dut.io.temporalResults(1)(bank).toBigInt)
              if (dut.io.temporalReady.toBigInt.testBit(bank)) temporalCount += 1
            }
            if (dut.io.temporalInputReady(0).toBigInt.testBit(bank)) temporalPending(bank) = None
            if (dut.io.bufferValid(0).toBigInt.testBit(bank))
              assert(dut.io.bufferData(0)(bank).toBigInt == dut.io.bufferData(1)(bank).toBigInt)
          }
          dut.clockDomain.waitSampling()
        }
        assert(accepted > 100 && retired > 100 && temporalCount > 100)
        println(s"PASS datapath/standalone 6000-cycle miter: $accepted accepted, $retired retired, $temporalCount temporal")
      }
  }
}
