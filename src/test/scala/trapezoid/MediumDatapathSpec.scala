package trapezoid

import org.scalatest.funsuite.AnyFunSuite
import spinal.core._
import spinal.core.sim._

class MediumDatapathSpec extends AnyFunSuite {
  protected def simulationCore: TrapezoidConfig =
    TrapezoidDatapathConfig("medium", true, false).core
  test("sliced medium command FIFO retains small FIFO handshake latency and mode-selected payloads") {
    import spinal.lib._
    import scala.collection.mutable
    import scala.util.Random
    val cfg = simulationCore
    class ComparedFifo extends Component {
      val io = new Bundle {
        val push = slave(Stream(PERowCommand(cfg)))
        val pop = master(Stream(PERowCommand(cfg)))
        val referenceReady = out Bool()
        val referenceValid = out Bool()
      }
      val actual = new PERowCommandFifo(cfg)
      actual.io.push <> io.push
      io.pop <> actual.io.pop
      val reference = new StreamFifoLowLatency(Bool(), depth = 4, latency = 1, useVec = false)
      reference.io.push.valid := io.push.valid
      reference.io.push.payload := False
      reference.io.pop.ready := io.pop.ready
      io.referenceReady := reference.io.push.ready
      io.referenceValid := reference.io.pop.valid
    }
    SimConfig.withVerilator.addSimulatorFlag("-CFLAGS -std=c++14")
      .addSimulatorFlag("-LDFLAGS -std=c++14")
      .compile(new ComparedFifo).doSim { dut =>
        dut.clockDomain.forkStimulus(10)
        dut.io.push.valid #= false
        dut.io.pop.ready #= false
        dut.clockDomain.waitSampling(10)
        val random = new Random(0x16128)
        val queued = mutable.Queue.empty[Vector[BigInt]]
        var pending: Option[Vector[BigInt]] = None
        var pendingMode = 0
        var accepted = 0
        var retired = 0
        val modes = Vector(TrapezoidDataflow.DenseIp, TrapezoidDataflow.TrIp,
          TrapezoidDataflow.TrGt, TrapezoidDataflow.TrGs)
        def fields(command: PERowCommand, mode: Int): Seq[BaseType] =
          Seq(command.endOfTile, command.responseTag).flatMap(_.flatten) ++
            (if (mode < 2) command.trip.flatten else command.gustavson.flatten)
        for (cycle <- 0 until 3500) {
          if (cycle == 1700) {
            dut.clockDomain.assertReset()
            dut.clockDomain.waitRisingEdge(3)
            dut.clockDomain.deassertReset()
            queued.clear()
          }
          if (pending.isEmpty && cycle < 2500 && random.nextBoolean()) {
            pendingMode = random.nextInt(4)
            pending = Some(fields(dut.io.push.payload, pendingMode).map { field =>
              val bits = BigInt(field.getBitsWidth, random)
              if (field.isInstanceOf[SInt] && bits.testBit(field.getBitsWidth - 1))
                bits - (BigInt(1) << field.getBitsWidth) else bits
            }.toVector)
          }
          dut.io.push.valid #= pending.nonEmpty
          dut.io.push.payload.mode #= modes(pendingMode)
          pending.foreach { values =>
            fields(dut.io.push.payload, pendingMode).zip(values).foreach {
              case (field: Bool, value) => field #= (value != 0)
              case (field: Bits, value) => field #= value
              case (field: UInt, value) => field #= value
              case (field: SInt, value) => field #= value
            }
          }
          dut.io.pop.ready #= (cycle >= 2500 || cycle % 31 >= 14)
          sleep(1)
          assert(dut.io.push.ready.toBoolean == dut.io.referenceReady.toBoolean)
          assert(dut.io.pop.valid.toBoolean == dut.io.referenceValid.toBoolean)
          if (dut.io.pop.valid.toBoolean) {
            assert(queued.nonEmpty)
            val mode = dut.io.pop.payload.mode.toEnum.position
            assert(Vector(BigInt(mode)) ++ fields(dut.io.pop.payload, mode).map(_.toBigInt) == queued.front)
            if (dut.io.pop.ready.toBoolean) { queued.dequeue(); retired += 1 }
          }
          if (dut.io.push.valid.toBoolean && dut.io.push.ready.toBoolean) {
            queued.enqueue(Vector(BigInt(pendingMode)) ++ pending.get)
            pending = None
            accepted += 1
          }
          dut.clockDomain.waitSampling()
        }
        assert(queued.isEmpty && accepted > 500 && retired > 500)
      }
  }

  test("medium scales only rows lanes fiber and MRN width while retaining small cache and FIFOs") {
    val small = TrapezoidDatapathConfig("small", true, false)
    val medium = TrapezoidDatapathConfig("medium", true, false)
    assert(medium.core.peRows == 16 && medium.core.macLanes == 128)
    assert(medium.core.fiberWidth == 128 && !medium.core.useWidePePipeline)
    assert(!medium.core.programmableMrn && small.core.programmableMrn)
    assert(medium.core.copy(peRows = 4, macLanes = 16, fiberWidth = 8,
      useWidePePipeline = small.core.useWidePePipeline,
      programmableMrn = small.core.programmableMrn) == small.core)
    assert(medium.clusters == small.clusters)
    assert(medium.core.mrnReductionLevels == 7)
    assert(medium.core.localLineWidth == 128)
    assert(medium.core.localDepthPerBank == 32)
    assert(medium.clusters.cache.capacityBytes == 8192)
    assert(medium.clusters.cache.clientCount == 14)
  }

  test("medium PE computes all 128 MACs with original compact FIFO timing and backpressure") {
    val cfg = simulationCore.copy(peRows = 1)
    SimConfig.withVerilator.addSimulatorFlag("-CFLAGS -std=c++14")
      .addSimulatorFlag("-LDFLAGS -std=c++14")
      .compile(new TrapezoidPERow(cfg)).doSim { dut =>
        dut.clockDomain.forkStimulus(10)
        dut.io.command.valid #= false
        dut.io.response.ready #= false
        dut.io.mrnProgram.valid #= false
        for (bank <- 0 until cfg.localBanks) {
          dut.io.temporalMrnInputs(bank).valid #= false
          dut.io.temporalMrnOutputs(bank).ready #= true
        }
        def zeroCommand(): Unit = {
          dut.io.command.payload.flatten.foreach {
            case v: Bool => v #= false
            case v: UInt => v #= 0
            case v: SInt => v #= 0
            case v: Bits => v #= 0
            case _: SpinalEnumCraft[_] => ()
          }
        }
        zeroCommand()
        dut.io.command.payload.mode #= TrapezoidDataflow.DenseIp
        dut.clockDomain.waitSampling(10)
        def supplyControls(aMasks: Vector[BigInt], bMasks: Vector[BigInt]): Unit = {
          if (cfg.externalBenesControl) {
            val controls = ExternalBenesSchedule.prepare(cfg, aMasks, bMasks).getOrElse(
              fail("directed PE command must be routable"))
            dut.io.command.payload.trip.aControls #= controls.a
            dut.io.command.payload.trip.bControls #= controls.b
          }
        }
        def run(mode: TrapezoidDataflow.E, full: Boolean, expected: BigInt, tag: Int,
            varied: Boolean = false): Unit = {
          zeroCommand()
          dut.io.command.payload.mode #= mode
          dut.io.command.payload.responseTag #= tag
          dut.io.command.payload.endOfTile #= true
          dut.io.command.payload.trip.a(0).valid #= true
          dut.io.command.payload.trip.b(0).valid #= true
          dut.io.command.payload.trip.a(0).tag #= 200
          dut.io.command.payload.trip.b(0).tag #= 255
          val coordinates = if (full) (0 until 128).toVector else Vector(0, 31, 63, 64, 95, 127)
          val mask = coordinates.foldLeft(BigInt(0))((bits, k) => bits.setBit(k))
          dut.io.command.payload.trip.a(0).mask #= mask
          dut.io.command.payload.trip.b(0).mask #= mask
          for (offset <- coordinates.indices) {
            val coordinate = coordinates(offset)
            dut.io.command.payload.trip.a(0).values(offset) #=
              (if (varied) (coordinate * 17 + 5) % 256 - 128 else -128)
            dut.io.command.payload.trip.b(0).values(offset) #=
              (if (varied) (coordinate * 31 + 11) % 256 - 128 else -128)
          }
          supplyControls(Vector(mask, BigInt(0)), Vector(mask, BigInt(0)))
          dut.io.command.valid #= true
          sleep(1)
          var waited = 0
          while (!dut.io.command.ready.toBoolean && waited < 1000) {
            dut.clockDomain.waitSampling(); sleep(1); waited += 1
          }
          assert(waited < 1000)
          dut.clockDomain.waitSampling()
          dut.io.command.valid #= false
          sleep(1)
          var elapsed = 0
          while (!dut.io.response.valid.toBoolean && elapsed < 1000) {
            dut.clockDomain.waitSampling(); sleep(1); elapsed += 1
          }
          // Include the acceptance edge; sampling after settle sees valid
          // immediately after the last register edge, not one delta later.
          assert(elapsed + 1 == cfg.pePipelineStages,
            s"$mode inclusive latency=${elapsed + 1} expected=${cfg.pePipelineStages}")
          def responseBits = dut.io.response.payload.flatten.map(_.toBigInt).toVector
          val snapshot = responseBits
          for (_ <- 0 until 17) {
            assert(dut.io.response.valid.toBoolean)
            assert(responseBits == snapshot)
            dut.clockDomain.waitSampling(); sleep(1)
          }
          assert(!dut.io.response.payload.overflow.toBoolean)
          assert(dut.io.response.payload.responseTag.toInt == tag)
          assert(dut.io.response.payload.effectualMacs.toInt == coordinates.size)
          assert(dut.io.response.payload.count.toInt == 1)
          val result = dut.io.response.payload.results(0)
          assert(result.row.toInt == 200 && result.column.toInt == 255)
          assert(result.value.toBigInt == expected)
          assert(result.endOfTile.toBoolean)
          assert(dut.io.controlPrepareCycles.toLong == 0)
          dut.io.response.ready #= true
          dut.clockDomain.waitSampling()
          dut.io.response.ready #= false
          dut.clockDomain.waitSampling(2)
        }
        run(TrapezoidDataflow.DenseIp, true, BigInt(128) * 16384, 1)
        run(TrapezoidDataflow.TrIp, true, BigInt(128) * 16384, 2)
        run(TrapezoidDataflow.TrIp, false, BigInt(6) * 16384, 3)
        val allCoordinates = (0 until 128).toVector
        val sparseCoordinates = Vector(0, 31, 63, 64, 95, 127)
        def variedSum(coordinates: Vector[Int]): BigInt = coordinates.map { coordinate =>
          BigInt((coordinate * 17 + 5) % 256 - 128) *
            ((coordinate * 31 + 11) % 256 - 128)
        }.sum
        run(TrapezoidDataflow.DenseIp, true, variedSum(allCoordinates), 4, varied = true)
        run(TrapezoidDataflow.TrIp, true, variedSum(allCoordinates), 5, varied = true)
        run(TrapezoidDataflow.TrIp, false, variedSum(sparseCoordinates), 6, varied = true)

        // Two A fibers and two B fibers use every source slot and all four
        // output coordinates, including compressed ranks above lane 63.
        zeroCommand()
        dut.io.command.payload.mode #= TrapezoidDataflow.TrIp
        dut.io.command.payload.responseTag #= 7
        dut.io.command.payload.endOfTile #= true
        val aCoordinates = Vector((0 until 64).toVector, (64 until 128).toVector)
        val bCoordinates = Vector((0 until 128 by 2).toVector, (1 until 128 by 2).toVector)
        def aValue(fiber: Int, coordinate: Int) = (coordinate * 17 + fiber * 7 + 5) % 256 - 128
        def bValue(fiber: Int, coordinate: Int) = (coordinate * 31 + fiber * 13 + 11) % 256 - 128
        for (fiber <- 0 until 2) {
          val a = dut.io.command.payload.trip.a(fiber)
          val b = dut.io.command.payload.trip.b(fiber)
          a.valid #= true; a.tag #= 200 + fiber
          b.valid #= true; b.tag #= 254 + fiber
          a.mask #= aCoordinates(fiber).foldLeft(BigInt(0))((bits, k) => bits.setBit(k))
          b.mask #= bCoordinates(fiber).foldLeft(BigInt(0))((bits, k) => bits.setBit(k))
          aCoordinates(fiber).zipWithIndex.foreach { case (k, index) => a.values(index) #= aValue(fiber, k) }
          bCoordinates(fiber).zipWithIndex.foreach { case (k, index) => b.values(index) #= bValue(fiber, k) }
        }
        supplyControls(aCoordinates.map(_.foldLeft(BigInt(0))((bits, k) => bits.setBit(k))),
          bCoordinates.map(_.foldLeft(BigInt(0))((bits, k) => bits.setBit(k))))
        dut.io.command.valid #= true
        sleep(1)
        assert(dut.io.command.ready.toBoolean)
        dut.clockDomain.waitSampling()
        dut.io.command.valid #= false
        sleep(1)
        var waited = 0
        while (!dut.io.response.valid.toBoolean && waited < 1000) {
          dut.clockDomain.waitSampling(); sleep(1); waited += 1
        }
        assert(waited + 1 == cfg.pePipelineStages)
        val response = dut.io.response.payload
        assert(!response.overflow.toBoolean && response.count.toInt == 4)
        assert(response.effectualMacs.toInt == 128 && response.responseTag.toInt == 7)
        val expected = (for (a <- 0 until 2; b <- 0 until 2) yield {
          (200 + a, 254 + b) -> aCoordinates(a).intersect(bCoordinates(b))
            .map(k => BigInt(aValue(a, k)) * bValue(b, k)).sum
        }).toMap
        val actual = response.results.map { result =>
          assert(result.valid.toBoolean && result.endOfTile.toBoolean)
          (result.row.toInt, result.column.toInt) -> result.value.toBigInt
        }.toMap
        assert(actual == expected)
        dut.io.response.ready #= true
        dut.clockDomain.waitSampling()
      }
  }
}
