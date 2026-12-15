package trapezoid

import org.scalatest.funsuite.AnyFunSuite
import spinal.core._
import spinal.core.sim._
import spinal.lib._
import scala.util.Random

class StaticMrnEquivalenceSpec extends AnyFunSuite {
  test("static MRN matches unprogrammed dynamic MRN cycle by cycle under mode switches temporal traffic and reset") {
    // Exercise both the small tree and all seven levels of the deployed tree.
    for (lanes <- Vector(16, 128)) {
      val cfg = TrapezoidDatapathConfig("medium", true, false).core.copy(
        peRows = 1, macLanes = lanes, programmableMrn = false)
      class ComparedMrn extends Component {
        val io = new Bundle {
          val input = slave(Stream(PERowReductionPayload(cfg)))
          val output = master(Stream(PERowReductionPayload(cfg)))
          val ignoredProgram = slave(Flow(SpatialMrnControlWrite(cfg)))
          val temporalInputs = Vec(slave(Stream(DualModeMrnRequest(cfg))), cfg.localBanks)
          val temporalOutputs = Vec(master(Stream(DualModeMrnResponse(cfg))), cfg.localBanks)
          val referenceReady = out Bool()
          val referenceValid = out Bool()
          val referencePayload = out(PERowReductionPayload(cfg))
          val referenceTemporalReady = out Bits(cfg.localBanks bits)
          val referenceTemporalValid = out Bits(cfg.localBanks bits)
          val referenceTemporalPayloads = out Vec(DualModeMrnResponse(cfg), cfg.localBanks)
        }
        val fixed = new DualModeRadixKMrnTree(cfg)
        val reference = new DualModeRadixKMrnTree(cfg.copy(programmableMrn = true))
        fixed.io.input <> io.input
        io.output <> fixed.io.output
        fixed.io.program <> io.ignoredProgram
        reference.io.input.valid := io.input.valid
        reference.io.input.payload := io.input.payload
        reference.io.output.ready := io.output.ready
        reference.io.program.valid := False
        reference.io.program.payload := SpatialMrnControlWrite(cfg).getZero
        io.referenceReady := reference.io.input.ready
        io.referenceValid := reference.io.output.valid
        io.referencePayload := reference.io.output.payload
        for (port <- 0 until cfg.localBanks) {
          fixed.io.temporalInputs(port) <> io.temporalInputs(port)
          io.temporalOutputs(port) <> fixed.io.temporalOutputs(port)
          reference.io.temporalInputs(port).valid := io.temporalInputs(port).valid
          reference.io.temporalInputs(port).payload := io.temporalInputs(port).payload
          reference.io.temporalOutputs(port).ready := io.temporalOutputs(port).ready
          io.referenceTemporalReady(port) := reference.io.temporalInputs(port).ready
          io.referenceTemporalValid(port) := reference.io.temporalOutputs(port).valid
          io.referenceTemporalPayloads(port) := reference.io.temporalOutputs(port).payload
        }
      }
      SimConfig.withVerilator.addSimulatorFlag("-CFLAGS -std=c++14")
        .addSimulatorFlag("-LDFLAGS -std=c++14")
        .compile(new ComparedMrn).doSim { dut =>
          val random = new Random(0x57A71C + lanes)
          val modes = Vector(TrapezoidDataflow.DenseIp, TrapezoidDataflow.TrIp,
            TrapezoidDataflow.TrGt, TrapezoidDataflow.TrGs)
          def clear(data: Data): Unit = data.flatten.foreach {
            case v: Bool => v #= false
            case v: UInt => v #= 0
            case v: SInt => v #= 0
            case v: Bits => v #= 0
            case _: SpinalEnumCraft[_] => ()
          }
          def signed(): BigInt = random.nextInt(8) match {
            case 0 => -(BigInt(1) << 31)
            case 1 => (BigInt(1) << 31) - 1
            case _ => BigInt(random.nextInt())
          }
          dut.clockDomain.forkStimulus(10)
          dut.io.input.valid #= false
          dut.io.output.ready #= false
          dut.io.ignoredProgram.valid #= false
          clear(dut.io.input.payload)
          dut.io.input.payload.mode #= TrapezoidDataflow.DenseIp
          dut.io.input.payload.mrnProfile #= SpatialMrnProfile.IpReduction
          for (port <- 0 until cfg.localBanks) {
            dut.io.temporalInputs(port).valid #= false
            dut.io.temporalOutputs(port).ready #= false
          }
          dut.clockDomain.waitSampling(10)
          var pending = false
          val temporalPending = Array.fill(cfg.localBanks)(false)
          var accepted = 0
          var retired = 0
          val temporalAccepted = Array.fill(cfg.localBanks)(0)
          val temporalRetired = Array.fill(cfg.localBanks)(0)
          val modeAccepted = Array.fill(4)(0)
          for (cycle <- 0 until 2800) {
            if (cycle == 1400) {
              dut.clockDomain.assertReset()
              dut.clockDomain.waitRisingEdge(3)
              dut.clockDomain.deassertReset()
            }
            if (!pending && cycle < 2300 && random.nextBoolean()) {
              val input = dut.io.input.payload
              clear(input)
              val mode = random.nextInt(4)
              input.mode #= modes(mode)
              input.mrnProfile #= (if (mode < 2) SpatialMrnProfile.IpReduction else SpatialMrnProfile.OrderedMerge)
              input.responseTag #= accepted % 16
              input.endOfTile #= random.nextBoolean()
              input.selectedColumns #= random.nextInt(3)
              val count = if (mode == 2) random.nextInt(5) else random.nextInt(lanes + 1)
              input.effectualMacs #= count
              for (lane <- 0 until lanes) {
                val entry = input.lanes(lane)
                entry.valid #= (lane < count)
                entry.segmentStart #= (lane == 0 || lane % 3 == 0)
                // IP deliberately also exercises non-monotone coordinates;
                // OrderedMerge must preserve the same error reporting.
                entry.row #= (if (mode == 2) random.nextInt(4) else lane / 32)
                entry.column #= (if (mode == 2 || cycle % 13 == 0) random.nextInt(4) else (lane % 32) / 3)
                entry.value #= signed()
                entry.destinationBank #= lane % 4
                entry.destinationWordOffset #= lane % 4
              }
              pending = true
            }
            dut.io.input.valid #= pending
            dut.io.output.ready #= (cycle >= 2300 || cycle % 43 >= 20)
            // Even legal/illegal writes to the static ABI must have no effect.
            val program = dut.io.ignoredProgram.payload
            program.flatten.foreach {
              case v: Bool => v #= random.nextBoolean()
              case v: Bits => v #= BigInt(v.getWidth, random)
              case v: UInt => v #= BigInt(v.getWidth, random)
              case _: SpinalEnumCraft[_] => ()
            }
            program.profile #= (if (random.nextBoolean()) SpatialMrnProfile.IpReduction else SpatialMrnProfile.OrderedMerge)
            program.mode #= (if (random.nextBoolean()) SpatialMrnNodeMode.IpReduce else SpatialMrnNodeMode.OrderedMerge)
            dut.io.ignoredProgram.valid #= random.nextBoolean()
            for (port <- 0 until cfg.localBanks) {
              val request = dut.io.temporalInputs(port)
              if (!temporalPending(port) && cycle < 2300 && random.nextInt(8) == 0) {
                clear(request.payload)
                request.payload.mode #= (if (random.nextBoolean()) MrnNodeMode.IpReduce else MrnNodeMode.GustavsonMerge)
                val row = random.nextInt(256)
                val column = random.nextInt(256)
                for ((entry, index) <- Seq(request.payload.left, request.payload.right).zipWithIndex) {
                  entry.valid #= random.nextBoolean()
                  entry.row #= (if (cycle % 3 == 0 || index == 0) row else random.nextInt(256))
                  entry.column #= (if (cycle % 3 == 0 || index == 0) column else random.nextInt(256))
                  entry.value #= signed()
                }
                temporalPending(port) = true
              }
              request.valid #= temporalPending(port)
              dut.io.temporalOutputs(port).ready #= (cycle >= 2300 || (cycle + port * 7) % 31 >= 12)
            }
            sleep(1)
            assert(dut.io.input.ready.toBoolean == dut.io.referenceReady.toBoolean, s"$lanes/$cycle input ready")
            assert(dut.io.output.valid.toBoolean == dut.io.referenceValid.toBoolean, s"$lanes/$cycle output valid")
            if (dut.io.output.valid.toBoolean) {
              assert(dut.io.output.payload.flatten.map(_.toBigInt) == dut.io.referencePayload.flatten.map(_.toBigInt),
                s"$lanes/$cycle output payload")
              if (dut.io.output.ready.toBoolean) retired += 1
            }
            if (pending && dut.io.input.ready.toBoolean) {
              modeAccepted(dut.io.input.payload.mode.toEnum.position) += 1
              pending = false; accepted += 1
            }
            for (port <- 0 until cfg.localBanks) {
              val request = dut.io.temporalInputs(port)
              val response = dut.io.temporalOutputs(port)
              assert(request.ready.toBoolean == dut.io.referenceTemporalReady.toBigInt.testBit(port))
              assert(response.valid.toBoolean == dut.io.referenceTemporalValid.toBigInt.testBit(port))
              if (response.valid.toBoolean) {
                assert(response.payload.flatten.map(_.toBigInt) == dut.io.referenceTemporalPayloads(port).flatten.map(_.toBigInt))
                if (response.ready.toBoolean) temporalRetired(port) += 1
              }
              if (temporalPending(port) && request.ready.toBoolean) {
                temporalPending(port) = false; temporalAccepted(port) += 1
              }
            }
            dut.clockDomain.waitSampling()
          }
          assert(!pending && !temporalPending.contains(true))
          assert(accepted > 100 && retired > 100 && modeAccepted.forall(_ > 20))
          assert(temporalAccepted.forall(_ > 100) && temporalRetired.forall(_ > 100))
          println(s"PASS $lanes-lane static/dynamic trace: accepted=$accepted retired=$retired " +
            s"modes=${modeAccepted.mkString(",")} temporal=${temporalRetired.mkString(",")}")
        }
    }
  }
}
