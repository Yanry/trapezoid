package trapezoid

import spinal.core.sim._
import spinal.core._
import spinal.lib._
import trapezoid.model.{BitmaskFiber, DenseMatrix, MatrixReference}

import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Path, Paths, StandardCopyOption}
import scala.collection.mutable
import scala.sys.process.Process
import scala.util.Random

/** Actual RTL descriptor-to-final-C-write-response cycle benchmark. */
object EndToEndCycleSimulation extends App {
  args.foreach { argument =>
    val parts = argument.stripPrefix("--").split("=", 2)
    require(parts.length == 2,
      s"expected --mode=..., --category=..., --samples=..., --sample=..., " +
        s"--timeout=..., --measurements=..., --dsp=true|false, --distribution=crossbar|benes, or --scale=..., got $argument")
    parts(0) match {
      case "mode" => System.setProperty("trapezoid.bench.mode", parts(1))
      case "category" => System.setProperty("trapezoid.bench.category", parts(1))
      case "samples" => System.setProperty("trapezoid.bench.samples", parts(1))
      case "sample" => System.setProperty("trapezoid.bench.sample", parts(1))
      case "timeout" => System.setProperty("trapezoid.bench.timeout", parts(1))
      case "scale" => System.setProperty("trapezoid.bench.scale", parts(1))
      case "dsp" => System.setProperty("trapezoid.bench.dsp", parts(1))
      case "distribution" => System.setProperty("trapezoid.bench.distribution", parts(1))
      case "outstanding" => System.setProperty("trapezoid.bench.outstanding", parts(1))
      case "pe-rows" => System.setProperty("trapezoid.bench.peRows", parts(1))
      case "pack-matched-operands" => System.setProperty("trapezoid.bench.packMatchedOperands", parts(1))
      case "timing-cuts" => System.setProperty("trapezoid.bench.timingCuts", parts(1))
      case "ms-basis-points" => System.setProperty("trapezoid.bench.msBasisPoints", parts(1))
      case "measurements" => System.setProperty("trapezoid.bench.measurements", parts(1))
      case other => throw new IllegalArgumentException(s"unknown benchmark option $other")
    }
  }
  private val benchmarkScale = sys.props.getOrElse("trapezoid.bench.scale", "small")
  private val mediumScale = benchmarkScale == "medium"
  private val mediumSmoke = benchmarkScale == "medium-smoke"
  private val paperScale = benchmarkScale == "paper"
  private val scaledPaperWorkload = benchmarkScale == "scaled-paper"
  require(Set("small", "medium", "medium-smoke", "scaled-paper", "paper").contains(benchmarkScale),
    s"unknown benchmark scale $benchmarkScale")
  private val modeFilter = sys.props.get("trapezoid.bench.mode")
  private val sampleFilter = sys.props.get("trapezoid.bench.sample").map(_.toInt)
  private val timeoutEdges = sys.props.get("trapezoid.bench.timeout")
    .map(_.toLong).getOrElse(1000000L)
  private val hardwareProfile = if (!paperScale && !scaledPaperWorkload) {
    EndToEndHardwareProfile.Unified
  } else modeFilter match {
    case Some("DenseIp") | Some("TrIp") => EndToEndHardwareProfile.IpOnly
    case Some("TrGt") => EndToEndHardwareProfile.TrGtOnly
    case Some("TrGs") => EndToEndHardwareProfile.TrGsOnly
    case Some(mode) => throw new IllegalArgumentException(
      s"unknown paper RTL mode $mode")
    case None => throw new IllegalArgumentException(
      s"$benchmarkScale RTL requires --mode=<DenseIp|TrIp|TrGt|TrGs>")
  }
  private val dimension = if (paperScale || scaledPaperWorkload || mediumScale) 128 else 16
  private val samplesPerCategory = sys.props.get("trapezoid.bench.samples")
    .map(_.toInt).getOrElse(if (scaledPaperWorkload || mediumScale || mediumSmoke) 1 else 3)
  require(samplesPerCategory >= 1)
  private val readLatencyCycles =
    sys.props.get("trapezoid.bench.readLatency").map(_.toInt).getOrElse(12)
  private val writeLatencyCycles =
    sys.props.get("trapezoid.bench.writeLatency").map(_.toInt).getOrElse(6)

  private val outstanding = sys.props.get("trapezoid.bench.outstanding").map(_.toInt)
  private val peRows = sys.props.get("trapezoid.bench.peRows").map(_.toInt)
  private val packMatchedOperands = sys.props.get("trapezoid.bench.packMatchedOperands").exists(_.toBoolean)
  private val timingCuts = sys.props.get("trapezoid.bench.timingCuts").exists(_.toBoolean)
  require(mediumScale || (peRows.isEmpty && !packMatchedOperands),
    "--pe-rows and matched operands require --scale=medium")
  require(mediumScale || mediumSmoke || outstanding.isEmpty, "--outstanding is for Unified medium only")
  private val distribution = sys.props.getOrElse("trapezoid.bench.distribution",
    if (mediumScale || mediumSmoke) "benes" else "crossbar")
  require(Set("crossbar", "benes").contains(distribution))
  private val mediumSystem = if (mediumScale || mediumSmoke)
    Some(UnifiedEndToEndRtlConfig("medium", preferDspMultipliers = true,
      useBenesDistribution = distribution == "benes", outstanding = outstanding,
      packMatchedOperands = packMatchedOperands, peRows = peRows, timingCuts = timingCuts)) else None
  private val baseCfg = if (mediumScale) mediumSystem.get.core
    else if (mediumSmoke) mediumSystem.get.core.copy(peRows = 1, macLanes = 16, fiberWidth = 8,
      pairScanMfiu = false, pairReduceMrn = false,
      benesSearchParallelism = if (distribution == "benes") 4 else 0)
    else if (paperScale) TrapezoidConfig.paper
    else if (scaledPaperWorkload) TrapezoidConfig.paper.copy(peRows = 1)
    else TrapezoidConfig(
      dataWidth = 8,
      accumulatorWidth = 32,
      coordinateWidth = 8,
      fiberWidth = 8,
      maxFibers = 2,
      macLanes = 16,
      cacheLineWords = 4,
      outputLanes = 4,
      peRows = 4,
      localBanks = 4,
      localWordsPerBank = 4,
      localDepthPerBank = 32,
      responseFifoDepth = 2
    )
  private val cfg = baseCfg.copy(preferDspMultipliers =
    sys.props.get("trapezoid.bench.dsp").map(_.toBoolean).getOrElse(mediumScale || mediumSmoke),
    useBenesDistribution = distribution == "benes", timingCuts = timingCuts)
  private val tileCfg = TrIpTileConfig(cfg, maxColumns = dimension,
    maxRowsOverride = if (paperScale) dimension else cfg.peRows * cfg.maxFibers)
  private val matrixCfg = TrIpMatrixConfig(tileCfg,
    maxMatrixRows = dimension, maxMatrixColumns = dimension,
    maxKTiles = dimension / cfg.fiberWidth)
  private val cacheClientCount = hardwareProfile match {
    case EndToEndHardwareProfile.Unified =>
      2 * cfg.localBanks + cfg.peRows + 2
    case EndToEndHardwareProfile.IpOnly => 2 * cfg.localBanks
    case EndToEndHardwareProfile.TrGtOnly => cfg.peRows + 1
    case EndToEndHardwareProfile.TrGsOnly => 2
  }
  private val cacheCfg = if (mediumScale || mediumSmoke) mediumSystem.get.cache
    else if (paperScale) {
    CacheConfig.paper(cacheClientCount)
  } else if (scaledPaperWorkload) {
    CacheConfig(
      wordWidth = 32,
      wordsPerLine = 16,
      addressWidth = 18,
      bankCount = 8,
      setsPerBank = 64,
      clientCount = cacheClientCount,
      requestIdWidth = 12,
      ways = 1)
  } else CacheConfig(
    wordWidth = 8,
    wordsPerLine = 16,
    addressWidth = 12,
    bankCount = 8,
    setsPerBank = 64,
    clientCount = cacheClientCount,
    requestIdWidth = 8,
    mshrsPerBank = 2,
    refillChannelCount = 2,
    dataRamStyle = "block"
  )
  private val gustCfg = GustavsonCacheConfig(
    GustavsonTileConfig(cfg,
      accumulatorEntries = if (scaledPaperWorkload) dimension
        else dimension * cfg.localBanks,
      fifoDepthPerSubrow = if (paperScale || scaledPaperWorkload || mediumScale || mediumSmoke) 32 else 8,
      bPrefetchDepth = if (paperScale || scaledPaperWorkload || mediumScale || mediumSmoke) 4 else 2),
    cacheCfg,
    maxLinesPerRow = if (paperScale) 256
      else if (scaledPaperWorkload || mediumScale || mediumSmoke) 32 else 8
  )
  private val systemCfg = EndToEndSystemConfig(
    matrixCfg, gustCfg, CacheClusterConfig(cacheCfg, clusterCount = 4),
    maxCResults = dimension * dimension)
  if (mediumScale) require(systemCfg == UnifiedEndToEndRtlConfig("medium",
    cfg.preferDspMultipliers, cfg.useBenesDistribution, outstanding, packMatchedOperands, peRows, timingCuts),
    "medium simulation and deployment must use the same sizing")
  private val fiberCacheCfg = FiberCacheConfig(cfg, cacheCfg)

  private val paperKernelDirectory = Paths.get(
    "simWorkspace", "paper-pe-row-kernel").toAbsolutePath.normalize()
  private val paperKernelSources = Vector(
    paperKernelDirectory.resolve("TrapezoidPERow.v"),
    paperKernelDirectory.resolve("MultiFiberIntersection.v"),
    paperKernelDirectory.resolve("DynamicColumnPacker.v"),
    paperKernelDirectory.resolve("OperandDistributionNetwork.v"),
    paperKernelDirectory.resolve("TrapezoidBenesRouteControl.sv")
  )
  private val routeControlSource = Paths.get(
    "src/main/resources/rtl/TrapezoidBenesRouteControl.sv")
    .toAbsolutePath.normalize()
  private val paperKernelInputs = Vector(
    Paths.get("src/main/scala/trapezoid/TrapezoidPERow.scala"),
    Paths.get("src/main/scala/trapezoid/MultiFiberIntersection.scala"),
    Paths.get("src/main/scala/trapezoid/TrapezoidTypes.scala"),
    Paths.get("src/main/scala/trapezoid/TrapezoidConfig.scala"),
    routeControlSource
  ).map(_.toAbsolutePath.normalize())

  private def paperKernelIsCurrent: Boolean = {
    paperKernelSources.forall(Files.isRegularFile(_)) && {
      val oldestOutput = paperKernelSources.map(path =>
        Files.getLastModifiedTime(path).toMillis).min
      val newestInput = paperKernelInputs.map(path =>
        Files.getLastModifiedTime(path).toMillis).max
      oldestOutput >= newestInput
    }
  }

  private def ensurePaperKernel(): Unit = if (!paperKernelIsCurrent) {
    Files.createDirectories(paperKernelDirectory)
    val java = Paths.get(System.getProperty("java.home"), "bin", "java").toString
    val status = Process(Seq(
      java,
      "-Xms1G",
      "-Xmx12G",
      "-XX:+UseG1GC",
      "-cp",
      System.getProperty("java.class.path"),
      "trapezoid.GeneratePaperPERowSimulationRtl",
      paperKernelDirectory.toString
    )).!
    require(status == 0,
      s"paper PE-row RTL generation failed with status $status")
    Files.copy(routeControlSource,
      paperKernelDirectory.resolve(routeControlSource.getFileName),
      StandardCopyOption.REPLACE_EXISTING)
    require(paperKernelSources.forall(Files.isRegularFile(_)),
      s"paper PE-row RTL is incomplete in $paperKernelDirectory")
  }

  private def markPaperKernelHierarchical(): Unit = {
    val peSource = paperKernelDirectory.resolve("TrapezoidPERow.v")
    val marker = "/*verilator hier_block*/"
    val source = new String(Files.readAllBytes(peSource), StandardCharsets.UTF_8)
    val cleaned = source.replace("\n  " + marker, "")
    val declaration = "module TrapezoidPERow ("
    val declarationIndex = cleaned.indexOf(declaration)
    require(declarationIndex >= 0,
      s"cannot locate TrapezoidPERow declaration in $peSource")
    val headerEnd = cleaned.indexOf(");", declarationIndex)
    require(headerEnd >= 0,
      s"cannot locate TrapezoidPERow port-list end in $peSource")
    val annotated = cleaned.substring(0, headerEnd + 2) +
      "\n  " + marker + cleaned.substring(headerEnd + 2)
    Files.write(peSource, annotated.getBytes(StandardCharsets.UTF_8))
  }

  if (paperScale || scaledPaperWorkload) {
    ensurePaperKernel()
    markPaperKernelHierarchical()
  }
  private val hierarchicalMedium = mediumScale && cfg.peRows > 1
  private val peFactory: TrapezoidConfig => TrapezoidPERowComponent =
    if (mediumScale || mediumSmoke) {
      val source = UnifiedMediumPeKernel.generate(cfg,
        Paths.get("simWorkspace", s"unified-$benchmarkScale-kernel").toAbsolutePath)
      if (hierarchicalMedium) {
        val rtl = new String(Files.readAllBytes(source), StandardCharsets.UTF_8)
        val start = rtl.indexOf(s"module ${UnifiedMediumPeKernel.definition} (")
        require(start >= 0)
        val end = rtl.indexOf(");", start)
        require(end > start, s"missing PE port-list terminator in $source")
        Files.write(source, (rtl.take(end + 2) + "\n  /*verilator hier_block*/" + rtl.drop(end + 2))
          .getBytes(StandardCharsets.UTF_8))
      }
      core => new UnifiedMediumPeKernel(core, source)
    } else if (paperScale || scaledPaperWorkload) {
      core => new PaperPERowBlackBox(core, paperKernelSources)
    } else {
      core => new TrapezoidPERow(core)
    }

  private val highlySparseBasisPoints = 50
  private val mildlySparseBasisPoints = sys.props.get("trapezoid.bench.msBasisPoints").map(_.toInt).getOrElse(2000)
  require(mildlySparseBasisPoints >= 100 && mildlySparseBasisPoints < 10000)
  private val denseBasisPoints = 10000

  private val ipABase = 0x100
  private val ipARegionLines = dimension * matrixCfg.maxKTiles *
    fiberCacheCfg.linesPerFiber
  private val ipBBase = ipABase + ipARegionLines + 0x100
  private val ipBRegionLines = matrixCfg.maxKTiles * dimension *
    fiberCacheCfg.linesPerFiber
  private val rowPointerBase = ipBBase + ipBRegionLines + 0x100
  private val aEntryBase = rowPointerBase + dimension + 0x100
  private val bDescriptorBase = aEntryBase + dimension * dimension + 0x100
  private val bRowBase = bDescriptorBase + dimension + 0x100
  private val cBase = bRowBase + dimension * dimension + 0x100

  private case class Category(name: String, aBasisPoints: Int,
                              bBasisPoints: Int, paperMode: String)
  private case class Workload(category: Category, sample: Int,
                              a: DenseMatrix, b: DenseMatrix)
  private case class PendingRead(channel: Int, bank: Int, address: Int,
                                 data: BigInt, readyEdge: Long)
  private case class PendingWrite(address: Int, readyEdge: Long)
  private case class Measurement(
      category: Category,
      sample: Int,
      mode: String,
      totalCycles: Long,
      firstWriteCycles: Long,
      readDmaActiveCycles: Long,
      writeDmaActiveCycles: Long,
      readRequests: Long,
      writeRequests: Long,
      cacheHits: Long,
      cacheMisses: Long,
      usefulMacs: Long,
      checksum: Long,
      benesCounters: Vector[Long],
      handshakeTrace: String)

  private val benesCounterNames = Vector("commands", "aCacheHits", "bCacheHits",
    "aFastRoutes", "bFastRoutes", "aSearches", "bSearches", "prepareCycles",
    "aSearchCycles", "bSearchCycles", "aBacktracks", "bBacktracks")

  private val categories = Vector(
    Category("HS x HS", highlySparseBasisPoints, highlySparseBasisPoints, "TrGt"),
    Category("HS x MS", highlySparseBasisPoints, mildlySparseBasisPoints, "TrGs"),
    Category("HS x D", highlySparseBasisPoints, denseBasisPoints, "TrGs"),
    Category("MS x MS", mildlySparseBasisPoints, mildlySparseBasisPoints, "TrIp"),
    Category("MS x D", mildlySparseBasisPoints, denseBasisPoints, "TrIp"),
    Category("D x D", denseBasisPoints, denseBasisPoints, "DenseIp")
  )
  private val modeOrder = Vector("DenseIp", "TrIp", "TrGt", "TrGs")
  private val categoryFilter = sys.props.get("trapezoid.bench.category").map(_.replace(" ", "").split(",").toSet)
  private val modes = modeFilter.map(_.split(",").toSet)
  require(categoryFilter.forall(_.subsetOf(categories.map(_.name.replace(" ", "")).toSet)),
    s"unknown benchmark category $categoryFilter")
  require(modes.forall(_.subsetOf(modeOrder.toSet)), s"unknown benchmark mode $modeFilter")
  private val selectedCategories = categories.filter(category =>
    categoryFilter.forall(_.contains(category.name.replace(" ", ""))))
  private val selectedModes = modeOrder.filter(mode => modes.forall(_.contains(mode)))
  require(selectedCategories.nonEmpty, s"unknown benchmark category $categoryFilter")
  require(selectedModes.nonEmpty, s"unknown benchmark mode $modeFilter")

  private def nonZerosFor(basisPoints: Int): Int =
    ((dimension.toLong * dimension * basisPoints + 5000) / 10000).toInt

  private def exactDensityMatrix(basisPoints: Int, seed: Int): DenseMatrix = {
    val cells = dimension * dimension
    val selected = (0 +: new Random(seed).shuffle((1 until cells).toVector))
      .take(nonZerosFor(basisPoints)).toSet
    DenseMatrix(Vector.tabulate(dimension, dimension) { (row, column) =>
      val index = row * dimension + column
      if (selected(index)) 1L + ((index + seed) & 3) else 0L
    })
  }

  private val workloads = categories.zipWithIndex.flatMap {
    case (category, categoryIndex) =>
      Vector.tabulate(samplesPerCategory) { sample =>
        Workload(category, sample,
          exactDensityMatrix(category.aBasisPoints,
            0x5100 + categoryIndex * 97 + sample),
          exactDensityMatrix(category.bBasisPoints,
            0x7900 + categoryIndex * 101 + sample))
      }
  }
  private val selectedWorkloads = workloads.filter(workload =>
    selectedCategories.contains(workload.category) &&
      sampleFilter.forall(_ == workload.sample))
  require(selectedWorkloads.nonEmpty, s"unknown benchmark sample $sampleFilter")

  private def encodeFiber(fiber: BitmaskFiber): BigInt = {
    val valueMask = (BigInt(1) << cfg.dataWidth) - 1
    val valuesOffset = 1 + cfg.fiberWidth
    val tagOffset = valuesOffset + cfg.fiberWidth * cfg.dataWidth
    var record = BigInt(1) | (fiber.mask << 1) |
      (BigInt(fiber.tag) << tagOffset)
    for (entry <- 0 until cfg.fiberWidth) {
      record |= (BigInt(fiber.values.lift(entry).getOrElse(0L)) & valueMask) <<
        (valuesOffset + entry * cfg.dataWidth)
    }
    record
  }

  private def encodeDenseFiber(tag: Int, dense: Vector[Long]): BigInt = {
    val allValid = (BigInt(1) << cfg.fiberWidth) - 1
    encodeFiber(BitmaskFiber(tag, cfg.fiberWidth, allValid, dense))
  }

  private def recordLines(record: BigInt): Vector[BigInt] = {
    val lineMask = (BigInt(1) << cacheCfg.lineWidth) - 1
    Vector.tabulate(fiberCacheCfg.linesPerFiber) { line =>
      (record >> (line * cacheCfg.lineWidth)) & lineMask
    }
  }

  private def ipMemory(workload: Workload, modeName: String): Map[Int, BigInt] = {
    val denseInput = modeName == "DenseIp"
    val kTiles = dimension / cfg.fiberWidth
    val aLines = for {
      row <- 0 until dimension
      tile <- 0 until kTiles
      dense = workload.a.values(row).slice(tile * cfg.fiberWidth,
        (tile + 1) * cfg.fiberWidth)
      fiber = if (denseInput) encodeDenseFiber(row, dense)
        else encodeFiber(MatrixReference.encodeFiber(row, dense))
      (data, line) <- recordLines(fiber).zipWithIndex
      ordinal = row * matrixCfg.maxKTiles + tile
    } yield ipABase + ordinal * fiberCacheCfg.linesPerFiber + line -> data
    val bLines = for {
      tile <- 0 until kTiles
      column <- 0 until dimension
      dense = Vector.tabulate(cfg.fiberWidth) { offset =>
        workload.b(tile * cfg.fiberWidth + offset, column)
      }
      fiber = if (denseInput) encodeDenseFiber(column, dense)
        else encodeFiber(MatrixReference.encodeFiber(column, dense))
      (data, line) <- recordLines(fiber).zipWithIndex
      ordinal = tile * matrixCfg.maxMatrixColumns + column
    } yield ipBBase + ordinal * fiberCacheCfg.linesPerFiber + line -> data
    (aLines ++ bLines).toMap
  }

  private def encodeAEntry(k: Int, value: Long): BigInt = {
    val valueMask = (BigInt(1) << cfg.dataWidth) - 1
    BigInt(1) | ((BigInt(value) & valueMask) << 1) |
      (BigInt(k) << (1 + cfg.dataWidth))
  }

  private def encodeBLine(entries: Seq[(Int, Long)]): BigInt = {
    val valueMask = (BigInt(1) << cfg.dataWidth) - 1
    entries.zipWithIndex.foldLeft(BigInt(0)) {
      case (line, ((column, value), lane)) =>
        val offset = lane * gustCfg.elementWidth
        line | (BigInt(1) << offset) |
          ((BigInt(value) & valueMask) << (offset + 1)) |
          (BigInt(column) << (offset + 1 + cfg.dataWidth))
    }
  }

  private def csrMemory(workload: Workload): Map[Int, BigInt] = {
    val memory = mutable.Map.empty[Int, BigInt]
    var entryOrdinal = 0
    for (row <- 0 until dimension) {
      memory(rowPointerBase + row) = entryOrdinal
      for (k <- 0 until dimension if workload.a(row, k) != 0) {
        memory(aEntryBase + entryOrdinal) = encodeAEntry(k, workload.a(row, k))
        entryOrdinal += 1
      }
    }
    memory(rowPointerBase + dimension) = entryOrdinal

    var nextBAddress = bRowBase
    for (k <- 0 until dimension) {
      val entries = (0 until dimension).collect {
        case column if workload.b(k, column) != 0 =>
          column -> workload.b(k, column)
      }
      val groups = if (entries.isEmpty) Vector(Vector.empty[(Int, Long)])
        else entries.grouped(gustCfg.elementsPerLine).map(_.toVector).toVector
      memory(bDescriptorBase + k) = BigInt(nextBAddress) |
        (BigInt(groups.size) << cacheCfg.addressWidth)
      groups.foreach { group =>
        memory(nextBAddress) = encodeBLine(group)
        nextBAddress += 1
      }
    }
    memory.toMap
  }

  private def usefulMacs(workload: Workload): Long = (for {
    row <- 0 until dimension
    k <- 0 until dimension
    if workload.a(row, k) != 0
    column <- 0 until dimension
    if workload.b(k, column) != 0
  } yield 1L).sum

  private def signed(value: BigInt, width: Int): Long = {
    val sign = BigInt(1) << (width - 1)
    val modulus = BigInt(1) << width
    (if ((value & sign) != 0) value - modulus else value).toLong
  }

  private def decodeResult(data: BigInt): ((Int, Int), Long) = {
    require((data & 1) == 1)
    val coordinateMask = (BigInt(1) << cfg.coordinateWidth) - 1
    val row = ((data >> 1) & coordinateMask).toInt
    val column = ((data >> (1 + cfg.coordinateWidth)) & coordinateMask).toInt
    val valueBits = (data >> (1 + 2 * cfg.coordinateWidth)) &
      ((BigInt(1) << cfg.accumulatorWidth) - 1)
    (row, column) -> signed(valueBits, cfg.accumulatorWidth)
  }

  private def checksum(values: collection.Map[(Int, Int), Long]): Long =
    values.toSeq.sortBy(_._1).foldLeft(0L) {
      case (sum, ((row, column), value)) =>
        sum + value * (row * dimension + column + 1L)
    }

  private def expectedEntries(workload: Workload): Map[(Int, Int), Long] = {
    val expected = MatrixReference.multiply(workload.a, workload.b)
    (for {
      row <- 0 until dimension
      column <- 0 until dimension
      value = expected(row, column)
      if value != 0
    } yield (row, column) -> value).toMap
  }

  private val simConfig = SimConfig.withVerilator
    .addSimulatorFlag("-CFLAGS -std=c++14")
    .addSimulatorFlag("-LDFLAGS -std=c++14")
    .addSimulatorFlag("-Wno-MODDUP")
  if (paperScale || hierarchicalMedium) {
    simConfig.addSimulatorFlag("--hierarchical")
    simConfig.addSimulatorFlag("--verilate-jobs 1")
    simConfig.addSimulatorFlag("--build-dep-bin /usr/bin/verilator_bin")
    simConfig.addSimulatorFlag("--output-split 20000")
    simConfig.addSimulatorFlag("--output-split-cfuncs 20000")
  }

  private val measurements = mutable.ArrayBuffer.empty[Measurement]
  private val compiled = if (mediumScale) {
    val directory = Paths.get("simWorkspace", "unified-medium-rtl").toAbsolutePath
    Files.createDirectories(directory)
    val report = SpinalConfig(targetDirectory = directory.toString).generateVerilog(
      new UnifiedEndToEndSystem(systemCfg, peFactory, hardwareProfile))
    simConfig.compile(report)
  } else simConfig.compile(new UnifiedEndToEndSystem(systemCfg, peFactory, hardwareProfile))
  compiled.doSim { dut =>
    dut.clockDomain.forkStimulus(10)
    for (row <- 0 until cfg.peRows) dut.io.mrnProgram(row).valid #= false
    dut.io.clear #= false
    dut.io.descriptor.valid #= false
    dut.io.dmaReadRequest.ready #= true
    dut.io.dmaReadResponse.valid #= false
    dut.io.dmaReadResponse.payload.bank #= 0
    dut.io.dmaReadResponse.payload.address #= 0
    dut.io.dmaReadResponse.payload.data #= 0
    dut.io.dmaReadResponse.payload.error #= false
    if (cacheCfg.refillChannelCount > 1) {
      for (channel <- 0 until cacheCfg.refillChannelCount - 1) {
        dut.io.extraDmaReadRequests(channel).ready #= true
        dut.io.extraDmaReadResponses(channel).valid #= false
        dut.io.extraDmaReadResponses(channel).payload.bank #= 0
        dut.io.extraDmaReadResponses(channel).payload.address #= 0
        dut.io.extraDmaReadResponses(channel).payload.data #= 0
        dut.io.extraDmaReadResponses(channel).payload.error #= false
      }
    }
    dut.io.dmaWriteRequest.ready #= true
    dut.io.dmaWriteResponse.valid #= false
    dut.io.dmaWriteResponse.payload.address #= 0
    dut.io.dmaWriteResponse.payload.error #= false

    def readBenesCounters(): Vector[Long] = benesCounterNames.map { name =>
      (0 until cfg.peRows).map { row =>
        dut.io.benesPerformance(row).elements.find(_._1 == name).get._2
          .asInstanceOf[spinal.core.UInt].toLong
      }.sum
    }

    def run(workload: Workload, modeName: String): Measurement = {
      dut.io.clear #= true
      dut.io.descriptor.valid #= false
      dut.io.dmaReadResponse.valid #= false
      if (cacheCfg.refillChannelCount > 1) {
        for (channel <- 0 until cacheCfg.refillChannelCount - 1) {
          dut.io.extraDmaReadResponses(channel).valid #= false
        }
      }
      dut.io.dmaWriteResponse.valid #= false
      dut.clockDomain.waitSampling(2)
      dut.io.clear #= false

      val benesStart = readBenesCounters()
      def benesDeltas = readBenesCounters().zip(benesStart).map {
        case (after, before) => (after - before) & 0xffffffffL
      }
      val mode = modeName match {
        case "DenseIp" => TrapezoidDataflow.DenseIp
        case "TrIp" => TrapezoidDataflow.TrIp
        case "TrGt" => TrapezoidDataflow.TrGt
        case "TrGs" => TrapezoidDataflow.TrGs
      }
      val memory = ipMemory(workload, modeName) ++ csrMemory(workload)
      val expected = expectedEntries(workload)
      val observed = mutable.Map.empty[(Int, Int), Long]
      val pendingReads = mutable.ArrayBuffer.empty[PendingRead]
      val pendingWrites = mutable.Queue.empty[PendingWrite]
      val activeReads = Array.fill[Option[PendingRead]](
        cacheCfg.refillChannelCount)(None)
      var activeWrite: Option[PendingWrite] = None
      var edge = 0L
      var startEdge = -1L
      var firstWriteEdge = -1L
      var finalEdge = -1L
      var readRequests = 0L
      var writeRequests = 0L
      var readActiveCycles = 0L
      var writeActiveCycles = 0L
      val trace = java.security.MessageDigest.getInstance("SHA-256")
      def tracePort[T <: Data](port: Stream[T]): Unit = {
        trace.update(if (port.valid.toBoolean) 1.toByte else 0.toByte)
        trace.update(if (port.ready.toBoolean) 1.toByte else 0.toByte)
        if (port.valid.toBoolean) {
          for (field <- port.payload.flatten) {
            val bytes = field.toBigInt.toByteArray
            trace.update(bytes.length.toByte)
            trace.update(bytes)
          }
        }
      }
      dut.io.descriptor.payload.mode #= mode
      dut.io.descriptor.payload.rowCount #= dimension
      dut.io.descriptor.payload.columnCount #= dimension
      dut.io.descriptor.payload.kTileCount #= dimension / cfg.fiberWidth
      dut.io.descriptor.payload.ipABaseAddress #= ipABase
      dut.io.descriptor.payload.ipBBaseAddress #= ipBBase
      dut.io.descriptor.payload.csrRowPointerBase #= rowPointerBase
      dut.io.descriptor.payload.csrAEntryBase #= aEntryBase
      dut.io.descriptor.payload.csrBRowDescriptorBase #= bDescriptorBase
      dut.io.descriptor.payload.cBaseAddress #= cBase
      dut.io.descriptor.valid #= true

      while (finalEdge < 0 && edge < timeoutEdges) {
        for (channel <- activeReads.indices if activeReads(channel).isEmpty) {
          val readyIndex = pendingReads.indexWhere(read =>
            read.channel == channel && read.readyEdge <= edge + 1)
          if (readyIndex >= 0) {
            activeReads(channel) = Some(pendingReads.remove(readyIndex))
          }
        }
        if (activeWrite.isEmpty &&
            pendingWrites.headOption.exists(_.readyEdge <= edge + 1)) {
          activeWrite = Some(pendingWrites.dequeue())
        }
        if (activeReads.exists(_.nonEmpty) || pendingReads.nonEmpty) {
          readActiveCycles += 1
        }
        if (activeWrite.nonEmpty || pendingWrites.nonEmpty) writeActiveCycles += 1

        dut.io.dmaReadRequest.ready #= true
        dut.io.dmaReadResponse.valid #= activeReads(0).nonEmpty
        activeReads(0).foreach { response =>
          dut.io.dmaReadResponse.payload.bank #= response.bank
          dut.io.dmaReadResponse.payload.address #= response.address
          dut.io.dmaReadResponse.payload.data #= response.data
          dut.io.dmaReadResponse.payload.error #= false
        }
        if (cacheCfg.refillChannelCount > 1) {
          for (channel <- 1 until cacheCfg.refillChannelCount) {
            val externalChannel = channel - 1
            dut.io.extraDmaReadRequests(externalChannel).ready #= true
            dut.io.extraDmaReadResponses(externalChannel).valid #=
              activeReads(channel).nonEmpty
            activeReads(channel).foreach { response =>
              dut.io.extraDmaReadResponses(externalChannel).payload.bank #=
                response.bank
              dut.io.extraDmaReadResponses(externalChannel).payload.address #=
                response.address
              dut.io.extraDmaReadResponses(externalChannel).payload.data #=
                response.data
              dut.io.extraDmaReadResponses(externalChannel).payload.error #=
                false
            }
          }
        }
        dut.io.dmaWriteRequest.ready #= true
        dut.io.dmaWriteResponse.valid #= activeWrite.nonEmpty
        activeWrite.foreach { response =>
          dut.io.dmaWriteResponse.payload.address #= response.address
          dut.io.dmaWriteResponse.payload.error #= false
        }

        sleep(1)
        tracePort(dut.io.descriptor)
        tracePort(dut.io.dmaReadRequest)
        tracePort(dut.io.dmaReadResponse)
        tracePort(dut.io.dmaWriteRequest)
        tracePort(dut.io.dmaWriteResponse)
        for (channel <- 1 until cacheCfg.refillChannelCount) {
          tracePort(dut.io.extraDmaReadRequests(channel - 1))
          tracePort(dut.io.extraDmaReadResponses(channel - 1))
        }
        trace.update(if (dut.io.busy.toBoolean) 1.toByte else 0.toByte)
        trace.update(if (dut.io.done.toBoolean) 1.toByte else 0.toByte)
        trace.update(if (dut.io.error.toBoolean) 1.toByte else 0.toByte)
        val descriptorFire = dut.io.descriptor.valid.toBoolean &&
          dut.io.descriptor.ready.toBoolean
        val readRequestFires = (0 until cacheCfg.refillChannelCount).map {
          case 0 => dut.io.dmaReadRequest.valid.toBoolean &&
            dut.io.dmaReadRequest.ready.toBoolean
          case channel =>
            val externalChannel = channel - 1
            dut.io.extraDmaReadRequests(externalChannel).valid.toBoolean &&
              dut.io.extraDmaReadRequests(externalChannel).ready.toBoolean
        }
        val readResponseFires = (0 until cacheCfg.refillChannelCount).map {
          case 0 => activeReads(0).nonEmpty &&
            dut.io.dmaReadResponse.ready.toBoolean
          case channel =>
            val externalChannel = channel - 1
            activeReads(channel).nonEmpty &&
              dut.io.extraDmaReadResponses(externalChannel).ready.toBoolean
        }
        val writeRequestFire = dut.io.dmaWriteRequest.valid.toBoolean &&
          dut.io.dmaWriteRequest.ready.toBoolean
        val writeResponseFire = activeWrite.nonEmpty &&
          dut.io.dmaWriteResponse.ready.toBoolean
        val writeAddress = if (writeRequestFire)
          dut.io.dmaWriteRequest.payload.address.toInt else 0
        val writeData = if (writeRequestFire)
          dut.io.dmaWriteRequest.payload.data.toBigInt else BigInt(0)

        dut.clockDomain.waitSampling()
        edge += 1
        if (mediumScale && modeName == "TrIp" && edge % 100000 == 0) {
          val counters = benesCounterNames.zip(benesDeltas).toMap
          println(s"${workload.category.name} TrIp edge=$edge writes=$writeRequests/${expected.size} " +
            s"commands=${counters("commands")} prepareCycles=${counters("prepareCycles")} " +
            s"aBacktracks=${counters("aBacktracks")} bBacktracks=${counters("bBacktracks")}")
        }

        if (descriptorFire) {
          startEdge = edge
          dut.io.descriptor.valid #= false
        }
        for (channel <- 0 until cacheCfg.refillChannelCount
             if readRequestFires(channel)) {
          val (readBank, readAddress) = if (channel == 0) {
            (dut.io.dmaReadRequest.payload.bank.toInt,
              dut.io.dmaReadRequest.payload.address.toInt)
          } else {
            val externalChannel = channel - 1
            (dut.io.extraDmaReadRequests(externalChannel).payload.bank.toInt,
              dut.io.extraDmaReadRequests(externalChannel).payload.address.toInt)
          }
          require(memory.contains(readAddress),
            s"$modeName requested unmapped line $readAddress on channel $channel")
          require(readBank == (readAddress & (cacheCfg.bankCount - 1)))
          pendingReads += PendingRead(channel, readBank, readAddress,
            memory(readAddress), edge + readLatencyCycles)
          readRequests += 1
        }
        for (channel <- 0 until cacheCfg.refillChannelCount
             if readResponseFires(channel)) {
          activeReads(channel) = None
        }
        if (writeRequestFire) {
          if (firstWriteEdge < 0) firstWriteEdge = edge
          observed += decodeResult(writeData)
          pendingWrites.enqueue(PendingWrite(writeAddress,
            edge + writeLatencyCycles))
          writeRequests += 1
        }
        if (writeResponseFire) activeWrite = None
        if (dut.io.done.toBoolean) finalEdge = edge
      }

      require(startEdge >= 0, s"$modeName descriptor was not accepted")
      val trgsRows = (0 until cfg.peRows).map { row =>
        s"$row:(state=${dut.io.trgsDebugState(row).toInt}," +
          s"inFlight=${dut.io.trgsDebugInFlight(row).toLong}," +
          s"response=${dut.io.trgsDebugResponseActive.toBigInt.testBit(row)}," +
          s"pending=0x${dut.io.trgsDebugPendingResults(row).toBigInt.toString(16)}," +
          s"storage=0x${dut.io.trgsDebugStorageBusy(row).toBigInt.toString(16)}," +
          s"issued=0x${dut.io.trgsDebugMergeIssued(row).toBigInt.toString(16)})"
      }.mkString(";")
      require(finalEdge >= 0,
        s"$modeName ${workload.category.name} sample ${workload.sample} timed out: " +
          s"trgtPhase=${dut.io.trgtPhase.toInt}, " +
          s"schedulerBusy=${dut.io.trgtSchedulerBusy.toBoolean}, " +
          s"fifo=${dut.io.trgtFifoOccupancy.toInt}, " +
          s"trgsAssigned=${dut.io.trgsAssignedTiles.toLong}, " +
          s"trgsCompleted=${dut.io.trgsCompletedTiles.toLong}, " +
          s"trgsAllocated=0x${dut.io.trgsAllocated.toBigInt.toString(16)}, " +
          s"trgsBusy=0x${dut.io.trgsBusy.toBigInt.toString(16)}, " +
          s"trgsDone=0x${dut.io.trgsDone.toBigInt.toString(16)}, " +
          s"adapterBusy=${dut.io.trgsAdapterBusy.toBoolean}, " +
          s"issued=${dut.io.gustavsonIssuedTiles.toLong}, " +
          s"csrDone=${dut.io.gustavsonDescriptorDone.toBoolean}, " +
          s"writes=$writeRequests/${expected.size}, rows=$trgsRows")
      require(!dut.io.error.toBoolean,
        s"$modeName ${workload.category.name} reported an RTL error")
      val observedMap = observed.toMap
      val resultDifferences = (observedMap.keySet ++ expected.keySet).toVector.sorted
        .collect {
          case coordinate if observedMap.get(coordinate) != expected.get(coordinate) =>
            s"$coordinate:${observedMap.get(coordinate)}!=${expected.get(coordinate)}"
        }.take(8)
      val differenceContributions = resultDifferences.map { difference =>
        val coordinate = difference.takeWhile(_ != ':')
          .stripPrefix("(").stripSuffix(")").split(',').map(_.trim.toInt)
        val row = coordinate(0)
        val column = coordinate(1)
        val aEntries = (0 until dimension).collect {
          case k if workload.a(row, k) != 0 => k -> workload.a(row, k)
        }
        val contributions = (0 until dimension).collect {
          case k if workload.a(row, k) != 0 && workload.b(k, column) != 0 =>
            s"a=${aEntries.indexWhere(_._1 == k)},k=$k:" +
              s"${workload.a(row, k)}*${workload.b(k, column)}=" +
              s"${workload.a(row, k) * workload.b(k, column)}"
        }
        s"($row,$column)=[${contributions.mkString(",")}]," +
          s"aRow=[${aEntries.zipWithIndex.map { case ((k, value), ordinal) =>
            s"$ordinal:k$k=$value"
          }.mkString(",")}]"
      }
      val missingRows = expected.keySet.diff(observedMap.keySet).toVector
        .groupBy(_._1).toVector.sortBy(_._1)
        .map { case (row, coordinates) => s"$row:${coordinates.size}" }
      val aRowNonZeros = workload.a.values.zipWithIndex.collect {
        case (row, index) if row.exists(_ != 0) =>
          s"$index:${row.count(_ != 0)}"
      }
      require(observedMap == expected,
        s"$modeName ${workload.category.name} sample ${workload.sample} result mismatch: " +
          s"observed=${observedMap.size}, expected=${expected.size}, " +
          s"missingRows=${missingRows.mkString(",")}, " +
          s"aRows=${aRowNonZeros.mkString(",")}, " +
          s"assigned=${dut.io.trgtAssignedTiles.toLong}, " +
          s"completed=${dut.io.trgtCompletedTiles.toLong}, " +
          s"differences=${resultDifferences.mkString(",")}, " +
          s"contributions=${differenceContributions.mkString(";")}")
      require(writeRequests == expected.size)

      Measurement(workload.category, workload.sample, modeName,
        finalEdge - startEdge + 1,
        if (firstWriteEdge < 0) 0 else firstWriteEdge - startEdge + 1,
        readActiveCycles, writeActiveCycles, readRequests, writeRequests,
        dut.io.cacheHitCount.toLong, dut.io.cacheMissCount.toLong,
        usefulMacs(workload), checksum(observed),
        benesDeltas, trace.digest().map(byte => f"${byte & 255}%02x").mkString)
    }

    for (workload <- selectedWorkloads; mode <- selectedModes) {
      measurements += run(workload, mode)
      println(s"${workload.category.name} sample ${workload.sample} $mode passed in ${measurements.last.totalCycles} cycles")
    }
  }

  for (workload <- selectedWorkloads) {
    val selected = measurements.filter(measurement =>
      measurement.category == workload.category &&
        measurement.sample == workload.sample)
    require(selected.size == selectedModes.size)
    require(selected.map(_.checksum).distinct.size == 1,
      s"all modes must agree for ${workload.category.name} sample ${workload.sample}")
  }

  private def densityText(basisPoints: Int): String =
    f"${100.0 * nonZerosFor(basisPoints) / (dimension * dimension)}%.2f%%"

  private def average(category: Category, mode: String)
                     (select: Measurement => Long): Double = {
    val selected = measurements.filter(measurement =>
      measurement.category == category && measurement.mode == mode)
    val expectedSamples = selectedWorkloads.count(_.category == category)
    require(selected.size == expectedSamples)
    selected.map(select).sum.toDouble / selected.size
  }

  println("\nTrapezoid RTL descriptor-to-C-write-response end-to-end cycles")
  sys.props.get("trapezoid.bench.measurements").foreach { file =>
    val path = Paths.get(file).toAbsolutePath.normalize()
    Files.createDirectories(path.getParent)
    val header = Vector("category", "sample", "mode", "totalCycles",
      "firstWriteCycles", "readDmaActiveCycles", "writeDmaActiveCycles",
      "readRequests", "writeRequests", "cacheHits", "cacheMisses",
      "usefulMacs", "checksum") ++ benesCounterNames :+ "handshakeTrace"
    val rows = measurements.map { m =>
      (Vector[Any](m.category.name, m.sample, m.mode, m.totalCycles,
        m.firstWriteCycles, m.readDmaActiveCycles, m.writeDmaActiveCycles,
        m.readRequests, m.writeRequests, m.cacheHits, m.cacheMisses,
        m.usefulMacs, m.checksum) ++ m.benesCounters :+ m.handshakeTrace).mkString(",")
    }
    Files.write(path, (header.mkString(",") + "\n" + rows.mkString("\n") + "\n")
      .getBytes(StandardCharsets.UTF_8))
    println(s"Per-workload RTL measurements: $path")
  }
  println(s"Benchmark scale: $benchmarkScale")
  println(s"Operand distribution: $distribution")
  println(s"Matched operand packing: ${cfg.packMatchedOperands}")
  println(s"Timing cuts: ${cfg.timingCuts}")
  println(s"Matrix: ${dimension}x${dimension}; array: ${cfg.peRows} PE rows x " +
    s"${cfg.macLanes} MACs; cache: ${systemCfg.clusters.clusterCount} clusters x " +
    s"${systemCfg.clusters.banksPerCluster} banks")
  println(s"Cache line: ${cacheCfg.wordsPerLine} x ${cacheCfg.wordWidth}-bit; " +
    s"capacity: ${cacheCfg.capacityBytes} bytes; ways: ${cacheCfg.ways}")
  println(s"Cold cache; read DMA latency: $readLatencyCycles cycles; " +
    s"write response latency: $writeLatencyCycles cycles")
  println(s"Read refill channels: ${cacheCfg.refillChannelCount}; " +
    s"MSHRs per bank: ${cacheCfg.mshrsPerBank}")
  println(s"C write DMA: up to ${systemCfg.writeOutstandingDepth} ordered " +
    "outstanding requests")
  println("Boundary: unified descriptor acceptance through the final C DMA write response.")
  println(s"| Category | A density | B density | Paper mode | " +
    s"${selectedModes.mkString(" | ")} |")
  println(s"| :--- | ---: | ---: | :--- | " +
    s"${selectedModes.map(_ => "---:").mkString(" | ")} |")
  selectedCategories.foreach { category =>
    val cycles = selectedModes.map(mode =>
      f"${average(category, mode)(_.totalCycles)}%.1f")
    println(s"| ${category.name} | ${densityText(category.aBasisPoints)} | " +
      s"${densityText(category.bBasisPoints)} | ${category.paperMode} | " +
      s"${cycles.mkString(" | ")} |")
  }

  println("\nDetailed RTL measurements")
  println("| Category | Mode | Total | First C write | Read DMA active | " +
    "Write DMA active | Reads | Writes | Hits | Misses | Useful MACs |")
  println("| :--- | :--- | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: | ---: |")
  for (category <- selectedCategories; mode <- selectedModes) {
    println(f"| ${category.name}%s | $mode%s | " +
      f"${average(category, mode)(_.totalCycles)}%.1f | " +
      f"${average(category, mode)(_.firstWriteCycles)}%.1f | " +
      f"${average(category, mode)(_.readDmaActiveCycles)}%.1f | " +
      f"${average(category, mode)(_.writeDmaActiveCycles)}%.1f | " +
      f"${average(category, mode)(_.readRequests)}%.1f | " +
      f"${average(category, mode)(_.writeRequests)}%.1f | " +
      f"${average(category, mode)(_.cacheHits)}%.1f | " +
      f"${average(category, mode)(_.cacheMisses)}%.1f | " +
      f"${average(category, mode)(_.usefulMacs)}%.1f |")
  }
  if (hardwareProfile == EndToEndHardwareProfile.Unified && cfg.useBenesDistribution) {
    println("\nBenes RTL counter deltas summed across PE rows")
    println("| Category | Mode | " + benesCounterNames.mkString(" | ") + " |")
    println("| :--- | :--- | " + benesCounterNames.map(_ => "---:").mkString(" | ") + " |")
    for (category <- selectedCategories; mode <- selectedModes) {
      val counters = benesCounterNames.indices.map(index =>
        f"${average(category, mode)(_.benesCounters(index))}%.1f")
      println(s"| ${category.name} | $mode | ${counters.mkString(" | ")} |")
    }
  } else if (!cfg.useBenesDistribution) {
    println("\nCrossbar distribution: Beneš solver/cache/search counters are zero (legacy CSV columns retained).")
  }
  println("\nEvery total is counted from Verilator RTL clock edges. CSR pointer walking, " +
    "clustered-cache misses/refills, compute, result backpressure, and final C write " +
    "responses are inside the measured boundary.")
}

/** Full paper-array RTL end-to-end entry point.
  *
  * This reuses the descriptor/DMA/HBM driver above but selects the paper
  * hardware configuration before the benchmark object is initialized.  The
  * matrix is one 128x128 tile so the Gustavson accumulator capacity remains
  * the paper 128-entry tile capacity while the instantiated array is still
  * 128 PE rows x 128 MAC lanes.
  *
  * Run with:
  *   sbt -batch 'Test/runMain trapezoid.PaperUnifiedEndToEndCycleSimulation'
  *
  * Optional filters are shared with EndToEndCycleSimulation:
  *   -Dtrapezoid.bench.category='MS x MS'
  *   -Dtrapezoid.bench.mode=TrIp
  */
object PaperUnifiedEndToEndCycleSimulation extends App {
  if (!sys.env.contains("TRAPEZOID_PAPER_RTL_WORKER")) {
    val root = Paths.get("simWorkspace", "verilator-root")
      .toAbsolutePath.normalize()
    val bin = root.resolve("bin")
    Files.createDirectories(bin)

    def ensureLink(link: Path, target: Path): Unit = {
      if (!Files.exists(link)) Files.createSymbolicLink(link, target)
    }

    ensureLink(root.resolve("include"), Paths.get("/usr/share/verilator/include"))
    ensureLink(bin.resolve("verilator_bin"), Paths.get("/usr/bin/verilator_bin"))
    for (tool <- Seq("verilator_includer", "verilator_ccache_report",
        "verilator_difftree")) {
      ensureLink(bin.resolve(tool), Paths.get("/usr/share/verilator/bin", tool))
    }

    val requestedMode = args.collectFirst {
      case argument if argument.startsWith("--mode=") =>
        argument.stripPrefix("--mode=")
    }
    val modes = requestedMode match {
      case None | Some("all") => Vector("DenseIp", "TrIp", "TrGt", "TrGs")
      case Some(mode) => Vector(mode)
    }
    val commonArgs = args.filterNot(_.startsWith("--mode="))
    val java = Paths.get(System.getProperty("java.home"), "bin", "java").toString
    for (mode <- modes) {
      val status = Process(Seq(
        java,
        "-Xms1G",
        "-Xmx14G",
        "-XX:+UseG1GC",
        "-cp",
        System.getProperty("java.class.path"),
        "trapezoid.PaperUnifiedEndToEndCycleSimulation",
        s"--mode=$mode"
      ) ++ commonArgs, None,
        "TRAPEZOID_PAPER_RTL_WORKER" -> "1",
        "VERILATOR_ROOT" -> root.toString).!
      require(status == 0,
        s"paper RTL worker for $mode failed with status $status")
    }
  } else {
    args.foreach { argument =>
      val parts = argument.stripPrefix("--").split("=", 2)
      require(parts.length == 2,
        s"expected --mode=..., --category=..., or --samples=..., got $argument")
      parts(0) match {
        case "mode" => System.setProperty("trapezoid.bench.mode", parts(1))
        case "category" => System.setProperty("trapezoid.bench.category", parts(1))
        case "samples" => System.setProperty("trapezoid.bench.samples", parts(1))
        case "read-latency" =>
          System.setProperty("trapezoid.bench.readLatency", parts(1))
        case "write-latency" =>
          System.setProperty("trapezoid.bench.writeLatency", parts(1))
        case key => throw new IllegalArgumentException(s"unknown option --$key")
      }
    }
    System.setProperty("trapezoid.bench.scale", "paper")
    EndToEndCycleSimulation.main(args)
  }
}
