package trapezoid

import org.scalatest.funsuite.AnyFunSuite
import spinal.core._
import spinal.core.sim._

class DualModeMrnNodeSpec extends AnyFunSuite {
  private val cfg = TrapezoidConfig.small
  private def simConfig = SimConfig.withVerilator
    .addSimulatorFlag("-CFLAGS -std=c++14")
    .addSimulatorFlag("-LDFLAGS -std=c++14")

  test("MRN cell preserves full signed ranges overflow and unsigned coordinate ordering") {
    import scala.util.Random
    for (valueWidth <- Seq(32, 72)) {
      val testCfg = UnifiedEndToEndRtlConfig("small").core.copy(
        accumulatorWidth = valueWidth, peRows = 1)
      class CellHarness extends Component {
        val io = new Bundle {
          val left = in(MrnNodeEntry(testCfg))
          val right = in(MrnNodeEntry(testCfg))
          val result = out(DualModeMrnCellResult(testCfg))
        }
        io.result := DualModeMrnCell(testCfg,
          io.left.valid, io.left.row, io.left.column, io.left.value,
          io.right.valid, io.right.row, io.right.column, io.right.value)
      }
      simConfig.compile(new CellHarness).doSim { dut =>
        val random = new Random(0x9500 + valueWidth)
        val modulus = BigInt(1) << valueWidth
        val sign = modulus >> 1
        val extremes = Vector(-sign, sign - 1, BigInt(-1), BigInt(0), BigInt(1), -sign + 1)
        val coordinates = Vector(0, 1, 127, 128, 254, 255)
        for (cycle <- 0 until 4096) {
          val leftRow = if (cycle < 216) coordinates(cycle % 6) else random.nextInt(256)
          val leftColumn = if (cycle < 216) coordinates((cycle / 6) % 6) else random.nextInt(256)
          val rightRow = if (cycle < 216 || cycle % 3 == 0) leftRow else random.nextInt(256)
          val rightColumn = if (cycle < 216 || cycle % 3 == 0) leftColumn else random.nextInt(256)
          def value(index: Int): BigInt = {
            if (cycle < 216) extremes(index % extremes.size)
            else BigInt(valueWidth, random) - sign
          }
          val leftValue = value(cycle / 4)
          val rightValue = value(cycle / 24)
          val leftValid = (cycle & 1) != 0
          val rightValid = (cycle & 2) != 0
          dut.io.left.valid #= leftValid
          dut.io.right.valid #= rightValid
          dut.io.left.row #= leftRow
          dut.io.left.column #= leftColumn
          dut.io.right.row #= rightRow
          dut.io.right.column #= rightColumn
          dut.io.left.value #= leftValue
          dut.io.right.value #= rightValue
          sleep(1)
          val same = leftValid && rightValid && leftRow == rightRow && leftColumn == rightColumn
          val before = leftValid && rightValid &&
            (leftRow < rightRow || (leftRow == rightRow && leftColumn < rightColumn))
          val raw = if (same) (leftValue + rightValue) & (modulus - 1) else BigInt(0)
          val expected = if (raw >= sign) raw - modulus else raw
          assert(dut.io.result.sameCoordinate.toBoolean == same)
          assert(dut.io.result.leftBeforeRight.toBoolean == before)
          assert(dut.io.result.reducedValue.toBigInt == expected)
        }
      }
    }
  }

  test("dual-mode MRN reduces IP coordinates and merges Gustavson streams") {
    simConfig.compile(new DualModeMrnNode(cfg)).doSim { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.input.valid #= false
      dut.io.output.ready #= true

      def drive(mode: MrnNodeMode.E,
                left: (Boolean, Int, Int, Int),
                right: (Boolean, Int, Int, Int)): Unit = {
        dut.io.input.payload.mode #= mode
        dut.io.input.payload.left.valid #= left._1
        dut.io.input.payload.left.row #= left._2
        dut.io.input.payload.left.column #= left._3
        dut.io.input.payload.left.value #= left._4
        dut.io.input.payload.right.valid #= right._1
        dut.io.input.payload.right.row #= right._2
        dut.io.input.payload.right.column #= right._3
        dut.io.input.payload.right.value #= right._4
        dut.io.input.valid #= true
        while (!dut.io.input.ready.toBoolean) dut.clockDomain.waitSampling()
        dut.clockDomain.waitSampling()
        dut.io.input.valid #= false
        while (!dut.io.output.valid.toBoolean) dut.clockDomain.waitSampling()
      }

      drive(MrnNodeMode.IpReduce,
        (true, 2, 3, 7), (true, 2, 3, 11))
      assert(dut.io.output.payload.first.valid.toBoolean)
      assert(dut.io.output.payload.first.value.toLong == 18)
      assert(!dut.io.output.payload.second.valid.toBoolean)
      assert(dut.io.output.payload.consumeLeft.toBoolean)
      assert(dut.io.output.payload.consumeRight.toBoolean)
      dut.clockDomain.waitSampling()

      drive(MrnNodeMode.GustavsonMerge,
        (true, 1, 7, 5), (true, 2, 0, 9))
      assert(dut.io.output.payload.first.row.toInt == 1)
      assert(dut.io.output.payload.first.column.toInt == 7)
      assert(dut.io.output.payload.first.value.toLong == 5)
      assert(dut.io.output.payload.consumeLeft.toBoolean)
      assert(!dut.io.output.payload.consumeRight.toBoolean)
    }
  }

  test("mapper programming updates one addressed MRN node word") {
    val nodeCount = cfg.macLanes / 2
    simConfig.compile(new SpatialMrnControlMemory(
      cfg, level = 0, nodeCount = nodeCount, subtreeCapacity = 2,
      temporalPortPositions = Map(0 -> 1))).doSim { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.profile #= SpatialMrnProfile.OrderedMerge
      dut.io.program.valid #= false
      dut.clockDomain.waitSampling()

      assert(dut.io.nodeConfigs(1).mode.toEnum ==
        SpatialMrnNodeMode.OrderedMerge)
      assert(dut.io.nodeConfigs(1).temporalEnable.toBoolean)
      assert(dut.io.nodeConfigs(1).temporalOwner.toInt == 0)

      dut.io.program.payload.profile #= SpatialMrnProfile.OrderedMerge
      dut.io.program.payload.level #= 0
      dut.io.program.payload.node #= 1
      dut.io.program.payload.mode #= SpatialMrnNodeMode.IpReduce
      dut.io.program.payload.reduceOnEqual #= false
      dut.io.program.payload.checkOrdered #= false
      dut.io.program.payload.subtreeBase #= 2
      dut.io.program.payload.subtreeLength #= 1
      dut.io.program.payload.routeMode #= 1
      dut.io.program.payload.routeShift #= 1
      dut.io.program.payload.temporalEnable #= true
      dut.io.program.payload.temporalOwner #= 2
      dut.io.program.valid #= true
      dut.clockDomain.waitSampling()
      dut.io.program.valid #= false
      sleep(1)

      assert(dut.io.nodeConfigs(1).programmed.toBoolean)
      assert(dut.io.nodeConfigs(1).mode.toEnum == SpatialMrnNodeMode.IpReduce)
      assert(!dut.io.nodeConfigs(1).reduceOnEqual.toBoolean)
      assert(!dut.io.nodeConfigs(1).checkOrdered.toBoolean)
      assert(dut.io.nodeConfigs(1).subtreeBase.toInt == 2)
      assert(dut.io.nodeConfigs(1).subtreeLength.toInt == 1)
      assert(dut.io.nodeConfigs(1).routeMode.toInt == 1)
      assert(dut.io.nodeConfigs(1).routeShift.toInt == 1)
      assert(dut.io.nodeConfigs(1).temporalEnable.toBoolean)
      assert(dut.io.nodeConfigs(1).temporalOwner.toInt == 2)
      assert(!dut.io.nodeConfigs(0).programmed.toBoolean)
    }
  }

  test("temporal merge can preempt a held spatial payload") {
    simConfig.compile(new DualModeMrnLevel(cfg, level = 0, Map(0 -> 1)))
      .doSim { dut =>
        dut.clockDomain.forkStimulus(10)
        dut.io.program.valid #= false
        dut.io.input.valid #= true
        dut.io.input.payload.reduction.mode #= TrapezoidDataflow.TrGs
        dut.io.input.payload.reduction.endOfTile #= false
        dut.io.input.payload.reduction.responseTag #= 0
        dut.io.input.payload.reduction.overflow #= false
        dut.io.input.payload.reduction.selectedColumns #= 0
        dut.io.input.payload.reduction.effectualMacs #= 0
        dut.io.input.payload.reduction.mrnProfile #= SpatialMrnProfile.OrderedMerge
        dut.io.output.ready #= false
        for (lane <- 0 until cfg.macLanes) {
          val entry = dut.io.input.payload.reduction.lanes(lane)
          entry.valid #= false
          entry.segmentStart #= false
          entry.row #= 0
          entry.column #= 0
          entry.destinationBank #= 0
          entry.destinationWordOffset #= 0
          entry.value #= 0
          dut.io.input.payload.subtrees(lane).count #= 0
          dut.io.input.payload.subtrees(lane).head.row #= 0
          dut.io.input.payload.subtrees(lane).head.column #= 0
          dut.io.input.payload.subtrees(lane).head.destinationBank #= 0
          dut.io.input.payload.subtrees(lane).head.destinationWordOffset #= 0
          dut.io.input.payload.subtrees(lane).head.value #= 0
          dut.io.input.payload.subtrees(lane).tail.row #= 0
          dut.io.input.payload.subtrees(lane).tail.column #= 0
          dut.io.input.payload.subtrees(lane).tail.destinationBank #= 0
          dut.io.input.payload.subtrees(lane).tail.destinationWordOffset #= 0
          dut.io.input.payload.subtrees(lane).tail.value #= 0
        }
        for (port <- 0 until cfg.localBanks) {
          dut.io.temporalInputs(port).valid #= false
          dut.io.temporalInputs(port).payload.mode #= MrnNodeMode.GustavsonMerge
          dut.io.temporalInputs(port).payload.left.valid #= false
          dut.io.temporalInputs(port).payload.left.row #= 0
          dut.io.temporalInputs(port).payload.left.column #= 0
          dut.io.temporalInputs(port).payload.left.value #= 0
          dut.io.temporalInputs(port).payload.right.valid #= false
          dut.io.temporalInputs(port).payload.right.row #= 0
          dut.io.temporalInputs(port).payload.right.column #= 0
          dut.io.temporalInputs(port).payload.right.value #= 0
          dut.io.temporalOutputs(port).ready #= true
        }

        val request = dut.io.temporalInputs(0)
        request.payload.left.valid #= true
        request.payload.left.row #= 3
        request.payload.left.column #= 5
        request.payload.left.value #= 7
        request.payload.right.valid #= true
        request.payload.right.row #= 3
        request.payload.right.column #= 5
        request.payload.right.value #= 11
        request.valid #= true
        sleep(1)
        assert(!dut.io.input.ready.toBoolean)
        assert(request.ready.toBoolean)
        dut.clockDomain.waitSampling()
        request.valid #= false
        while (!dut.io.temporalOutputs(0).valid.toBoolean) {
          dut.clockDomain.waitSampling()
        }
        assert(dut.io.temporalOutputs(0).payload.first.value.toLong == 18)
      }
  }

  test("N-1 augmented tree reduces a six-lane segment across subtree boundaries") {
    val treeCfg = cfg.copy(maxFibers = 2, macLanes = 8, outputLanes = 4)
    simConfig.compile(new DualModeMrnTree(treeCfg)).doSim { dut =>
      dut.clockDomain.forkStimulus(10)
      dut.io.program.valid #= false
      dut.io.input.valid #= false
      dut.io.output.ready #= true
      for (port <- 0 until treeCfg.localBanks) {
        dut.io.temporalInputs(port).valid #= false
        dut.io.temporalInputs(port).payload.mode #= MrnNodeMode.GustavsonMerge
        dut.io.temporalInputs(port).payload.left.valid #= false
        dut.io.temporalInputs(port).payload.left.row #= 0
        dut.io.temporalInputs(port).payload.left.column #= 0
        dut.io.temporalInputs(port).payload.left.value #= 0
        dut.io.temporalInputs(port).payload.right.valid #= false
        dut.io.temporalInputs(port).payload.right.row #= 0
        dut.io.temporalInputs(port).payload.right.column #= 0
        dut.io.temporalInputs(port).payload.right.value #= 0
        dut.io.temporalOutputs(port).ready #= true
      }

      dut.io.input.payload.mode #= TrapezoidDataflow.TrIp
      dut.io.input.payload.mrnProfile #= SpatialMrnProfile.IpReduction
      dut.io.input.payload.endOfTile #= true
      dut.io.input.payload.overflow #= false
      dut.io.input.payload.responseTag #= 3
      dut.io.input.payload.selectedColumns #= 2
      dut.io.input.payload.effectualMacs #= 8
      for (lane <- 0 until treeCfg.macLanes) {
        val entry = dut.io.input.payload.lanes(lane)
        entry.valid #= true
        entry.segmentStart #= lane == 0 || lane == 6
        entry.row #= (if (lane < 6) 4 else 9)
        entry.column #= (if (lane < 6) 5 else 2)
        entry.destinationBank #= lane % treeCfg.localBanks
        entry.destinationWordOffset #= 0
        entry.value #= lane + 1
      }

      dut.io.input.valid #= true
      while (!dut.io.input.ready.toBoolean) dut.clockDomain.waitSampling()
      dut.clockDomain.waitSampling()
      dut.io.input.valid #= false
      while (!dut.io.output.valid.toBoolean) dut.clockDomain.waitSampling()

      assert(dut.io.output.payload.lanes(0).valid.toBoolean)
      assert(dut.io.output.payload.lanes(0).row.toInt == 4)
      assert(dut.io.output.payload.lanes(0).column.toInt == 5)
      assert(dut.io.output.payload.lanes(0).value.toLong == 21)
      assert(dut.io.output.payload.lanes(1).valid.toBoolean)
      assert(dut.io.output.payload.lanes(1).row.toInt == 9)
      assert(dut.io.output.payload.lanes(1).column.toInt == 2)
      assert(dut.io.output.payload.lanes(1).value.toLong == 15)
      for (lane <- 2 until treeCfg.macLanes) {
        assert(!dut.io.output.payload.lanes(lane).valid.toBoolean)
      }
      assert(!dut.io.output.payload.overflow.toBoolean)

      dut.clockDomain.waitSampling()
      dut.io.program.payload.profile #= SpatialMrnProfile.IpReduction
      dut.io.program.payload.level #= 0
      dut.io.program.payload.node #= 0
      dut.io.program.payload.mode #= SpatialMrnNodeMode.IpReduce
      dut.io.program.payload.reduceOnEqual #= true
      dut.io.program.payload.checkOrdered #= false
      dut.io.program.payload.subtreeBase #= 1
      dut.io.program.payload.subtreeLength #= 2
      dut.io.program.payload.routeMode #= 0
      dut.io.program.payload.routeShift #= 0
      dut.io.program.payload.temporalEnable #= true
      dut.io.program.payload.temporalOwner #= 0
      dut.io.program.valid #= true
      dut.clockDomain.waitSampling()
      dut.io.program.valid #= false

      dut.io.input.valid #= true
      while (!dut.io.input.ready.toBoolean) dut.clockDomain.waitSampling()
      dut.clockDomain.waitSampling()
      dut.io.input.valid #= false
      while (!dut.io.output.valid.toBoolean) dut.clockDomain.waitSampling()
      assert(dut.io.output.payload.overflow.toBoolean)
    }
  }
}
