package trapezoid

import spinal.core._

import java.nio.file.{Files, Path, Paths, StandardCopyOption}

object UnifiedEndToEndRtlConfig {
  private def core(scale: String): (TrapezoidConfig, Int) = scale match {
    case "small" =>
      TrapezoidConfig(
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
        responseFifoDepth = 2) -> 16
    case "scaled-paper" => TrapezoidConfig.paper.copy(peRows = 1) -> 128
    case "medium" => TrapezoidConfig(
      dataWidth = 8, accumulatorWidth = 32, coordinateWidth = 16,
      peRows = 16, macLanes = 128, fiberWidth = 128,
      maxFibers = 4, cacheLineWords = 16, outputLanes = 16,
      localBanks = 4, localWordsPerBank = 4, localDepthPerBank = 128,
      responseFifoDepth = 2, externalBenesControl = false,
      lutMultipliersPerRow = 0, programmableMrn = false, localRamStyle = "block",
      // Registered FIFO occupancy breaks the command-ready -> temporal-valid
      // feedback through the shared TrGT engine. Paper m2s pipes do not.
      useWidePePipeline = false) -> 128
    case "paper" => TrapezoidConfig.paper -> 128
    case other => throw new IllegalArgumentException(
      s"unknown scale $other; expected small, medium, scaled-paper, or paper")
  }

  def apply(scale: String): EndToEndSystemConfig =
    apply(scale, preferDspMultipliers = scale == "medium",
      useBenesDistribution = scale == "medium")

  def apply(scale: String, preferDspMultipliers: Boolean,
      useBenesDistribution: Boolean = false,
      outstanding: Option[Int] = None, packMatchedOperands: Boolean = false,
      peRows: Option[Int] = None, timingCuts: Boolean = false): EndToEndSystemConfig = {
    val (sizedCore, dimension) = core(scale)
    require(peRows.forall(rows => scale == "medium" && (rows == 1 || rows == sizedCore.peRows)),
      "--pe-rows supports 1 or 16 for Unified medium")
    val folded = scale == "medium" && useBenesDistribution
    val cfg = sizedCore.copy(preferDspMultipliers = preferDspMultipliers,
      peRows = peRows.getOrElse(sizedCore.peRows), packMatchedOperands = packMatchedOperands,
      timingCuts = timingCuts,
      useBenesDistribution = useBenesDistribution,
      foldMfiu = folded, pipelineBenes = folded,
      pairScanMfiu = folded, pairReduceMrn = folded,
      benesSearchParallelism = if (folded) 32 else 0)
    val paperScale = scale == "paper"
    val scaledPaper = scale == "scaled-paper"
    val medium = scale == "medium"
    require(medium || outstanding.isEmpty, "--outstanding is for Unified medium only")
    val tileCfg = TrIpTileConfig(
      cfg,
      maxColumns = dimension,
      maxRowsOverride = if (paperScale) dimension
        else cfg.peRows * cfg.maxFibers)
    val matrixCfg = TrIpMatrixConfig(
      tileCfg,
      maxMatrixRows = dimension,
      maxMatrixColumns = dimension,
      maxKTiles = dimension / cfg.fiberWidth)
    val cacheClientCount = 2 * cfg.localBanks + cfg.peRows + 2
    val cacheCfg = if (medium) {
      // Line addresses (not byte addresses). 16 * 1024 * 64 B = 1 MiB.
      CacheConfig(wordWidth = 32, wordsPerLine = 16, addressWidth = 24,
        bankCount = 16, setsPerBank = 1024, clientCount = cacheClientCount,
        requestIdWidth = 13, ways = 1, maxOutstandingPerClient = outstanding.getOrElse(8),
        mshrsPerBank = 4, refillChannelCount = 4, dataRamStyle = "block")
    } else if (paperScale) {
      CacheConfig.paper(cacheClientCount)
    } else if (scaledPaper) {
      CacheConfig(
        wordWidth = 32,
        wordsPerLine = 16,
        addressWidth = 18,
        bankCount = 8,
        setsPerBank = 64,
        clientCount = cacheClientCount,
        requestIdWidth = 12,
        ways = 1)
    } else {
      CacheConfig(
        wordWidth = 8,
        wordsPerLine = 16,
        addressWidth = 12,
        bankCount = 8,
        setsPerBank = 64,
        clientCount = cacheClientCount,
        requestIdWidth = 8,
        mshrsPerBank = 2,
        refillChannelCount = 2,
        dataRamStyle = "block")
    }
    val gustCfg = GustavsonCacheConfig(
      GustavsonTileConfig(
        cfg,
        accumulatorEntries = if (scaledPaper) dimension
          else dimension * cfg.localBanks,
        fifoDepthPerSubrow = if (paperScale || scaledPaper || medium) 32 else 8,
        bPrefetchDepth = if (paperScale || scaledPaper || medium) 4 else 2),
      cacheCfg,
      maxLinesPerRow = if (paperScale) 256 else if (scaledPaper || medium) 32 else 8)

    EndToEndSystemConfig(
      matrixCfg,
      gustCfg,
      CacheClusterConfig(cacheCfg, clusterCount = 4),
      maxCResults = dimension * dimension)
  }
}

/** Generates one RTL top containing all four dataflows and one shared array. */
object GenerateUnifiedEndToEndSystem extends App {
  private val options = args.map { argument =>
    val parts = argument.stripPrefix("--").split("=", 2)
    require(parts.length == 2, s"expected --name=value, got $argument")
    parts(0) -> parts(1)
  }.toMap
  private val scale = options.getOrElse("scale", "small")
  private val outputDirectory = Paths.get(options.getOrElse(
    "output", s"generated-unified-$scale")).toAbsolutePath.normalize()
  require(options.keySet.subsetOf(Set("scale", "output", "dsp", "distribution", "outstanding",
    "pe-rows", "pack-matched-operands", "timing-cuts")), "unknown generator option")
  private val dspOption = options.getOrElse("dsp", if (scale == "medium") "true" else "false")
  require(Set("true", "false").contains(dspOption), "--dsp must be true or false")
  private val distribution = options.getOrElse("distribution", if (scale == "medium") "benes" else "crossbar")
  require(Set("crossbar", "benes").contains(distribution),
    "--distribution must be crossbar or benes")
  private val systemCfg = UnifiedEndToEndRtlConfig(scale,
    preferDspMultipliers = dspOption.toBoolean,
    useBenesDistribution = distribution == "benes",
    outstanding = options.get("outstanding").map(_.toInt),
    packMatchedOperands = options.get("pack-matched-operands").exists(_.toBoolean),
    timingCuts = options.get("timing-cuts").exists(_.toBoolean),
    peRows = options.get("pe-rows").map(_.toInt))

  Files.createDirectories(outputDirectory)
  private val mediumKernel = if (scale == "medium") Some(UnifiedMediumPeKernel.generate(
    systemCfg.core, outputDirectory.resolve("pe-kernel"))) else None
  private val factory: TrapezoidConfig => TrapezoidPERowComponent = mediumKernel match {
    case Some(source) => core => new UnifiedMediumPeKernel(core, source)
    case None => core => new TrapezoidPERow(core)
  }
  SpinalConfig(
    mode = Verilog,
    targetDirectory = outputDirectory.toString,
    oneFilePerComponent = false
  ).generate(new UnifiedEndToEndSystem(
    systemCfg,
    peFactory = factory,
    hardwareProfile = EndToEndHardwareProfile.Unified))

  // Preserve the existing deployment file list: one top plus SRAM/solver RTL.
  mediumKernel.foreach { source =>
    Files.write(outputDirectory.resolve("UnifiedEndToEndSystem.v"), Files.readAllBytes(source),
      java.nio.file.StandardOpenOption.APPEND)
  }

  private val resourceDirectory = Paths.get(
    "src/main/resources/rtl").toAbsolutePath.normalize()
  private def copyResource(name: String): Unit = {
    val source: Path = resourceDirectory.resolve(name)
    if (Files.isRegularFile(source)) {
      Files.copy(source, outputDirectory.resolve(name),
        StandardCopyOption.REPLACE_EXISTING)
    }
  }
  copyResource("TrapezoidSram.v")
  copyResource("TrapezoidBenesRouteControl.sv")

  println(s"Generated unified four-mode RTL ($scale) in $outputDirectory")
  println("Top module: UnifiedEndToEndSystem")
  println(s"Operand distribution: $distribution")
  println(s"Matched operand packing: ${systemCfg.core.packMatchedOperands}")
  println(s"Timing cuts: ${systemCfg.core.timingCuts}")
  println(s"Shared array: ${systemCfg.core.peRows} PE rows x " +
    s"${systemCfg.core.macLanes} MAC lanes")
  println(s"Cache: ${systemCfg.cache.capacityBytes} bytes, ${systemCfg.cache.lineWidth}-bit line, " +
    s"${systemCfg.cache.bankCount} banks, ${systemCfg.cache.clientCount} clients, ${systemCfg.cache.refillChannelCount} refill channels")
}
