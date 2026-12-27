package trapezoid

import org.scalatest.funsuite.AnyFunSuite
import spinal.core._
import spinal.core.sim._

class UnifiedMediumConfigSpec extends AnyFunSuite {
  test("medium full-width PE elaborates with internal Benes and four fibers") {
    val cfg = UnifiedEndToEndRtlConfig("medium").core
    val kernel = UnifiedMediumPeKernel.generate(cfg,
      java.nio.file.Paths.get("target/unified-medium-pe-check"))
    val lines = scala.io.Source.fromFile(kernel.toFile)
    try assert(lines.getLines().exists(_.contains(".SEARCH_PARALLELISM")))
    finally lines.close()
  }
  test("matched operands require an internally controlled medium Benes fabric") {
    val baseline = UnifiedEndToEndRtlConfig("medium")
    assert(!baseline.core.packMatchedOperands)
    val single = UnifiedEndToEndRtlConfig("medium", true, true, packMatchedOperands = true, peRows = Some(1))
    assert(single.core == baseline.core.copy(peRows = 1, packMatchedOperands = true))
    assert(single.cache.clientCount == 11 && single.matrix.tile.maxRows == 4)
    assertThrows[IllegalArgumentException](single.core.copy(pairScanMfiu = false))
    assertThrows[IllegalArgumentException](single.core.copy(externalBenesControl = true))
    assertThrows[IllegalArgumentException](UnifiedEndToEndRtlConfig("medium", true, false, packMatchedOperands = true))
    assertThrows[IllegalArgumentException](UnifiedEndToEndRtlConfig("small", true, true, packMatchedOperands = true))
  }
  test("Unified medium has shared-array scheduler capacity and 1 MiB 512-bit cache") {
    val system = UnifiedEndToEndRtlConfig("medium")
    assert(system == UnifiedEndToEndRtlConfig("medium", true, true))
    assert(system.cache.maxOutstandingPerClient == 8)
    val narrower = UnifiedEndToEndRtlConfig("medium", true, true, Some(4))
    assert(narrower.clusters.localCache.maxOutstandingPerClient == 4)
    assert(narrower.cache.capacityBytes == system.cache.capacityBytes)
    assertThrows[IllegalArgumentException](UnifiedEndToEndRtlConfig("medium", true, true, Some(0)))
    val c = system.core
    assert(c.foldMfiu && c.pipelineBenes && c.benesSearchParallelism == 32)
    assert(c.pairScanMfiu && c.pairReduceMrn)
    for (base <- Seq(UnifiedEndToEndRtlConfig("small", true, true).core,
      UnifiedEndToEndRtlConfig("medium", true, false).core,
      TrapezoidDatapathConfig("medium", true, true).core)) {
      assert(!base.foldMfiu && !base.pipelineBenes && base.benesSearchParallelism == 0)
      assert(!base.pairScanMfiu && !base.pairReduceMrn)
    }
    assertThrows[IllegalArgumentException](c.copy(benesSearchParallelism = 31))
    assert(c.peRows == 16 && c.macLanes == 128 && c.fiberWidth == 128)
    assert(c.maxFibers == 4 && c.outputLanes == 16 && c.cacheLineWords == 16)
    assert(c.coordinateWidth == 16 && c.dataWidth == 8 && c.accumulatorWidth == 32)
    assert(c.localDepthPerBank / c.macLanesPerSubrow == 4)
    assert(c.localRamStyle == "block" && !c.programmableMrn)
    assert(!c.useWidePePipeline)
    assert(c.useBenesDistribution && !c.externalBenesControl && c.lutMultipliersPerRow == 0)
    assert(system.cache.clientCount == 26 && system.cache.bankCount == 16)
    assert(system.clusters.clusterCount == 4 && system.cache.capacityBytes == 1024 * 1024)
    assert(system.cache.lineWidth == 512 && system.cache.refillChannelCount == 4)
    assert(system.clusters.localCache.capacityBytes * 4 == system.cache.capacityBytes)
    assert(system.gustavson.elementsPerLine == 16 && system.gustavson.maxLinesPerRow == 32)
    assert(system.cache.requestIdWidth >= 1 + log2Up(c.macLanes) + log2Up(system.gustavson.maxLinesPerRow))
    assert(FiberCacheConfig(c, system.cache).linesPerFiber == 3)
    assert(system.matrix.tile.maxRows == 64 && system.matrix.maxMatrixRows == 128)
    assert(system.matrix.maxKTiles == 1 && system.maxCResults == 128 * 128)
    val datapath = TrapezoidDatapathConfig("medium").core
    assert(datapath.maxFibers == 2 && datapath.coordinateWidth == 8 && datapath.localDepthPerBank == 32)
  }

  test("medium packer chooses four three two one columns from actual intersections") {
    val cfg = UnifiedEndToEndRtlConfig("medium", true, true).core
    SimConfig.withVerilator.addSimulatorFlag("-CFLAGS -std=c++14")
      .addSimulatorFlag("-LDFLAGS -std=c++14")
      .compile(new DynamicColumnPacker(cfg)).doSim { dut =>
        for (a <- 0 until 4) {
          dut.io.aValid(a) #= (a == 0)
          dut.io.aMask(a) #= ((BigInt(1) << 128) - 1)
          dut.io.bValid(a) #= true
        }
        for ((perColumn, columns) <- Vector(128 -> 1, 64 -> 2, 42 -> 3, 32 -> 4)) {
          for (b <- 0 until 4) dut.io.bMask(b) #= ((BigInt(1) << perColumn) - 1)
          sleep(1)
          assert(dut.io.selectedColumns.toInt == columns)
          assert(dut.io.selectedMatches.toInt == perColumn * columns)
        }
      }
  }

  test("medium scheduler and cache elaborate with one full-width PE diagnostic") {
    val base = UnifiedEndToEndRtlConfig("medium", true, true)
    val cfg = base.core.copy(peRows = 1)
    val matrix = base.matrix.copy(tile = base.matrix.tile.copy(core = cfg, maxRowsOverride = 4))
    val gust = base.gustavson.copy(tile = base.gustavson.tile.copy(core = cfg))
    val config = base.copy(matrix = matrix, gustavson = gust)
    SpinalConfig(targetDirectory = "target/unified-medium-one-row-check",
      debugComponents = scala.collection.mutable.HashSet[Class[_]](classOf[UnifiedEndToEndSystem]))
      .generateVerilog(new UnifiedEndToEndSystem(config))
  }
}
