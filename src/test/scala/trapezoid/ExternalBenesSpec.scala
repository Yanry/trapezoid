package trapezoid

import org.scalatest.funsuite.AnyFunSuite
import spinal.core._
import spinal.core.sim._
import spinal.lib._
import scala.util.Random

/** Inherit full-width MAC, four-result and sliced FIFO/reset tests. */
class ExternalBenesMediumSpec extends MediumDatapathSpec {
  override protected def simulationCore: TrapezoidConfig =
    TrapezoidDatapathConfig.forDistribution("medium", true, "external-benes").core
}

class ExternalBenesSpec extends AnyFunSuite {
  test("medium external configuration has exact control width and mixed multiplier intent") {
    val base = TrapezoidDatapathConfig("medium", true, false)
    val external = TrapezoidDatapathConfig.forDistribution("medium", true, "external-benes")
    val cfg = external.core
    assert(cfg.useBenesDistribution && cfg.externalBenesControl)
    assert(cfg.benesControlWidth == 1664 && cfg.lutMultipliersPerRow == 8)
    assert((cfg.macLanes - cfg.lutMultipliersPerRow) * cfg.peRows == 1920)
    assert(cfg.copy(useBenesDistribution = false, externalBenesControl = false,
      lutMultipliersPerRow = 0) == base.core)
    assert(external.clusters == base.clusters)
    assertThrows[IllegalArgumentException] {
      cfg.copy(useBenesDistribution = false)
    }
  }

  test("host solver agrees with exhaustive four-lane fabric including partial and impossible multicasts") {
    val possible = (0 until (1 << 12)).map(bits =>
      ExternalBenesSchedule.evaluate(Vector(0, 1, 2, 3), BigInt(bits))).toSet
    for (a <- -1 until 4; b <- -1 until 4; c <- -1 until 4; d <- -1 until 4) {
      val mapping = Vector(a, b, c, d)
      val exists = possible.exists(route => mapping.indices.forall(i => mapping(i) < 0 || route(i) == mapping(i)))
      assert(ExternalBenesSchedule.solve(mapping).isDefined == exists, s"mapping=$mapping")
    }
    assertThrows[IllegalArgumentException] { ExternalBenesSchedule.solve(Vector(0, 1, 2, 4)) }
    assertThrows[IllegalArgumentException] { ExternalBenesSchedule.solve(Vector(0, 1, 2, 3), 1) }
  }

  test("host controls drive the actual 128-lane fabric with arbitrary reachable multicast patterns") {
    val cfg = TrapezoidDatapathConfig.forDistribution("medium", true, "external-benes").core
    val random = new Random(0xB3E5)
    val mappings = Vector.tabulate(24) { _ =>
      val permutation = random.shuffle((0 until 128).toVector)
      permutation.zipWithIndex.map { case (source, out) => if (out % 7 == 0) -1 else source }
    } ++ Vector.tabulate(8)(source => Vector.fill(128)(source * 17))
    val schedules = mappings.map(mapping => ExternalBenesSchedule.solve(mapping).getOrElse(
      fail(s"reachable route rejected: $mapping")))
    // Fully arbitrary multicast search can be expensive offline. Independently
    // exercise arbitrary compiler-provided legal control words as well.
    val arbitrary = Vector.fill(24)(BigInt(cfg.benesControlWidth, random)).map { controls =>
      ExternalBenesSchedule.evaluate((0 until 128).toVector, controls) -> controls
    }
    SimConfig.withVerilator.addSimulatorFlag("-CFLAGS -std=c++14")
      .addSimulatorFlag("-LDFLAGS -std=c++14")
      .compile(new BenesDistributionFabric(cfg)).doSim { dut =>
        for (source <- 0 until 128) dut.io.sources(source) #= ((source << 1) | 1)
        for ((mapping, controls) <- mappings.zip(schedules) ++ arbitrary) {
          dut.io.controls #= controls
          sleep(1)
          for (out <- mapping.indices if mapping(out) >= 0)
            assert(dut.io.outputs(out).toInt == ((mapping(out) << 1) | 1))
        }
      }
  }

  test("known MFIU multicast failure requests splitting while single fiber pairs route") {
    val cfg = TrapezoidDatapathConfig("small", true, true).core
    val a = Vector(BigInt(0x69), BigInt(0xA6))
    val b = Vector(BigInt(0xEE), BigInt(0x37))
    assert(ExternalBenesSchedule.prepare(cfg, a, b).isEmpty)
    for (ai <- 0 until 2; bi <- 0 until 2)
      assert(ExternalBenesSchedule.prepare(cfg,
        Vector.tabulate(2)(i => if (i == ai) a(i) else BigInt(0)),
        Vector.tabulate(2)(i => if (i == bi) b(i) else BigInt(0))).isDefined)
  }

  test("external controls remain paired through mixed-mode commands stalls and reset") {
    val cfg = TrapezoidDatapathConfig("small", true, true).core.copy(peRows = 1,
      externalBenesControl = true, lutMultipliersPerRow = 8)
    val referenceCfg = cfg.copy(useBenesDistribution = false, externalBenesControl = false,
      lutMultipliersPerRow = 0)
    class ComparedPe extends Component {
      val io = new Bundle {
        val command = slave(Stream(PERowCommand(cfg)))
        val response = master(Stream(PERowResponse(cfg)))
        val referenceReady = out Bool()
        val referenceValid = out Bool()
        val referenceResponse = out(PERowResponse(cfg))
      }
      val actual = new TrapezoidPERow(cfg)
      val reference = new TrapezoidPERow(referenceCfg)
      actual.io.command <> io.command
      io.response <> actual.io.response
      reference.io.command.valid := io.command.valid
      reference.io.command.payload.mode := io.command.payload.mode
      reference.io.command.payload.responseTag := io.command.payload.responseTag
      reference.io.command.payload.endOfTile := io.command.payload.endOfTile
      reference.io.command.payload.trip.a := io.command.payload.trip.a
      reference.io.command.payload.trip.b := io.command.payload.trip.b
      reference.io.command.payload.gustavson := io.command.payload.gustavson
      reference.io.response.ready := io.response.ready
      io.referenceReady := reference.io.command.ready
      io.referenceValid := reference.io.response.valid
      io.referenceResponse := reference.io.response.payload
      for (pe <- Seq(actual, reference)) {
        pe.io.mrnProgram.valid := False
        pe.io.mrnProgram.payload := SpatialMrnControlWrite(cfg).getZero
        for (bank <- 0 until cfg.localBanks) {
          pe.io.temporalMrnInputs(bank).valid := False
          pe.io.temporalMrnInputs(bank).payload := DualModeMrnRequest(cfg).getZero
          pe.io.temporalMrnOutputs(bank).ready := True
        }
      }
    }
    SimConfig.withVerilator.addSimulatorFlag("-CFLAGS -std=c++14")
      .addSimulatorFlag("-LDFLAGS -std=c++14")
      .compile(new ComparedPe).doSim { dut =>
        dut.clockDomain.forkStimulus(10)
        dut.io.command.valid #= false
        dut.io.response.ready #= false
        dut.clockDomain.waitSampling(10)
        val random = new Random(0xC07A01)
        val modes = Vector(TrapezoidDataflow.DenseIp, TrapezoidDataflow.TrIp,
          TrapezoidDataflow.TrGt, TrapezoidDataflow.TrGs)
        var pending = false
        var accepted = 0
        var retired = 0
        for (cycle <- 0 until 2400) {
          if (cycle == 1200) {
            dut.clockDomain.assertReset()
            dut.clockDomain.waitRisingEdge(3)
            dut.clockDomain.deassertReset()
          }
          if (!pending && cycle < 2000 && random.nextBoolean()) {
            val cmd = dut.io.command.payload
            cmd.flatten.foreach {
              case v: Bool => v #= false
              case v: Bits => v #= 0
              case v: UInt => v #= 0
              case v: SInt => v #= 0
              case _: SpinalEnumCraft[_] => ()
            }
            val mode = modes(random.nextInt(4))
            cmd.mode #= mode
            cmd.responseTag #= accepted % 16
            cmd.endOfTile #= random.nextBoolean()
            var a = Vector.fill(2)(BigInt(8, random))
            var b = Vector.fill(2)(BigInt(8, random))
            var controls = ExternalBenesSchedule.prepare(cfg, a, b)
            if (controls.isEmpty) {
              a = a.updated(1, BigInt(0)); b = b.updated(1, BigInt(0))
              controls = ExternalBenesSchedule.prepare(cfg, a, b)
            }
            cmd.trip.aControls #= controls.get.a
            cmd.trip.bControls #= controls.get.b
            for (fiber <- 0 until 2) {
              cmd.trip.a(fiber).valid #= true; cmd.trip.b(fiber).valid #= true
              cmd.trip.a(fiber).tag #= 200 + fiber
              cmd.trip.b(fiber).tag #= 254 + fiber
              cmd.trip.a(fiber).mask #= a(fiber); cmd.trip.b(fiber).mask #= b(fiber)
              for (k <- 0 until 8) {
                cmd.trip.a(fiber).values(k) #= random.nextInt(256) - 128
                cmd.trip.b(fiber).values(k) #= random.nextInt(256) - 128
              }
            }
            for (lane <- 0 until 4) {
              val source = if (mode == TrapezoidDataflow.TrGt) lane * cfg.macLanesPerSubrow else 0
              cmd.gustavson.a(source).valid #= true
              cmd.gustavson.a(source).row #= 250
              cmd.gustavson.a(source).k #= 37
              cmd.gustavson.a(source).value #= random.nextInt(256) - 128
              cmd.gustavson.b(lane).valid #= random.nextBoolean()
              cmd.gustavson.b(lane).aIndex #= source
              cmd.gustavson.b(lane).k #= 37
              cmd.gustavson.b(lane).column #= lane / 2
              cmd.gustavson.b(lane).value #= random.nextInt(256) - 128
            }
            pending = true
          }
          dut.io.command.valid #= pending
          dut.io.response.ready #= (cycle >= 2000 || cycle % 41 >= 23)
          sleep(1)
          assert(dut.io.command.ready.toBoolean == dut.io.referenceReady.toBoolean)
          assert(dut.io.response.valid.toBoolean == dut.io.referenceValid.toBoolean)
          if (dut.io.response.valid.toBoolean) {
            assert(dut.io.response.payload.flatten.map(_.toBigInt) ==
              dut.io.referenceResponse.flatten.map(_.toBigInt))
            if (dut.io.response.ready.toBoolean) retired += 1
          }
          if (pending && dut.io.command.ready.toBoolean) { pending = false; accepted += 1 }
          dut.clockDomain.waitSampling()
        }
        assert(!pending && accepted > 400 && retired > 400)
      }
  }
}
