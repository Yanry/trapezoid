package trapezoid

import spinal.core._
import spinal.lib._

/** Only the physical compute, local storage and cache blocks.
  * All task scheduling and connections between these blocks are external.
  */
case class TrapezoidDatapathConfig(core: TrapezoidConfig, clusters: CacheClusterConfig) {
  require(core.accumulatorWidth % 8 == 0,
    "local SRAM uses byte masks")
}

object TrapezoidDatapathConfig {
  def forDistribution(scale: String, preferDspMultipliers: Boolean,
      distribution: String): TrapezoidDatapathConfig = {
    require(Set("benes", "crossbar", "external-benes").contains(distribution))
    val base = apply(scale, preferDspMultipliers, useBenesDistribution = distribution != "crossbar")
    if (distribution == "external-benes") {
      require(scale == "medium", "external-benes deployment currently supports medium")
      base.copy(core = base.core.copy(externalBenesControl = true, lutMultipliersPerRow = 8))
    } else base
  }

  def apply(scale: String = "small", preferDspMultipliers: Boolean = true): TrapezoidDatapathConfig =
    apply(scale, preferDspMultipliers, useBenesDistribution = scale != "medium")

  def apply(scale: String, preferDspMultipliers: Boolean,
      useBenesDistribution: Boolean): TrapezoidDatapathConfig = {
    // Reuse dimensions only; none of the system frontends are instantiated.
    if (scale == "medium") {
      val small = UnifiedEndToEndRtlConfig("small", preferDspMultipliers, useBenesDistribution)
      TrapezoidDatapathConfig(small.core.copy(peRows = 16, macLanes = 128,
        fiberWidth = 128, useWidePePipeline = false, programmableMrn = false), small.clusters)
    } else {
      val system = UnifiedEndToEndRtlConfig(scale, preferDspMultipliers, useBenesDistribution)
      TrapezoidDatapathConfig(system.core, system.clusters)
    }
  }
}

class TrapezoidDatapath(config: TrapezoidDatapathConfig) extends Component {
  private val cfg = config.core
  private val cacheCfg = config.clusters.cache
  val io = new Bundle {
    val commands = Vec(slave(Stream(PERowCommand(cfg))), cfg.peRows)
    val responses = Vec(master(Stream(PERowResponse(cfg))), cfg.peRows)
    // Keep the deployment ABI even when medium uses static MRN policies.
    val mrnProgram = Vec(slave(Flow(SpatialMrnControlWrite(cfg))), cfg.peRows)
    val temporalMrnInputs = Vec(Vec(slave(Stream(DualModeMrnRequest(cfg))),
      cfg.localBanks), cfg.peRows)
    val temporalMrnOutputs = Vec(Vec(master(Stream(DualModeMrnResponse(cfg))),
      cfg.localBanks), cfg.peRows)
    val localBuffers = Vec(slave(LocalBufferBus(cfg)), cfg.peRows)
    // cacheClear flushes cache transactions only. PE/FIFO reset uses reset.
    val cacheClear = in Bool()
    val cacheRequests = Vec(slave(Stream(CacheReadRequest(cacheCfg))), cacheCfg.clientCount)
    val cacheResponses = Vec(master(Stream(CacheReadResponse(cacheCfg))), cacheCfg.clientCount)
    val refillRequests = Vec(master(Stream(CacheRefillRequest(cacheCfg))), cacheCfg.refillChannelCount)
    val refillResponses = Vec(slave(Stream(CacheRefillResponse(cacheCfg))), cacheCfg.refillChannelCount)
    val cacheBankBusy = out Bits(cacheCfg.bankCount bits)
    val cacheClientOutstanding = out Bits(cacheCfg.clientCount bits)
    val cacheHits = out UInt(32 bits)
    val cacheMisses = out UInt(32 bits)
    val cacheRefills = out UInt(32 bits)
    val controlPrepareCycles = out Vec(UInt(32 bits), cfg.peRows)
    val routeCycles = out Vec(UInt(32 bits), cfg.peRows)
    val macCycles = out Vec(UInt(32 bits), cfg.peRows)
    val mrnCycles = out Vec(UInt(32 bits), cfg.peRows)
    val responseCycles = out Vec(UInt(32 bits), cfg.peRows)
    val benesPerformance = out Vec(BenesPerformanceCounters(), cfg.peRows)
  }

  val peRows = Array.fill(cfg.peRows)(new TrapezoidPERow(cfg))
  val localBuffers = Array.fill(cfg.peRows)(new BankedLocalBuffer(cfg))
  val cache = new ClusteredReadCache(config.clusters)
  for (row <- 0 until cfg.peRows) {
    val pe = peRows(row)
    pe.io.command <> io.commands(row)
    io.responses(row) <> pe.io.response
    pe.io.mrnProgram <> io.mrnProgram(row)
    for (bank <- 0 until cfg.localBanks) {
      pe.io.temporalMrnInputs(bank) <> io.temporalMrnInputs(row)(bank)
      io.temporalMrnOutputs(row)(bank) <> pe.io.temporalMrnOutputs(bank)
    }
    localBuffers(row).io.bus <> io.localBuffers(row)
    io.controlPrepareCycles(row) := pe.io.controlPrepareCycles
    io.routeCycles(row) := pe.io.routeCycles
    io.macCycles(row) := pe.io.macCycles
    io.mrnCycles(row) := pe.io.mrnCycles
    io.responseCycles(row) := pe.io.responseCycles
    io.benesPerformance(row) := pe.io.benesPerformance
  }
  cache.io.clear := io.cacheClear
  for (client <- 0 until cacheCfg.clientCount) {
    cache.io.requests(client) <> io.cacheRequests(client)
    io.cacheResponses(client) <> cache.io.responses(client)
  }
  for (channel <- 0 until cacheCfg.refillChannelCount) {
    val request = if (channel == 0) cache.io.refillRequest
      else cache.io.extraRefillRequests(channel - 1)
    val response = if (channel == 0) cache.io.refillResponse
      else cache.io.extraRefillResponses(channel - 1)
    io.refillRequests(channel) <> request
    response <> io.refillResponses(channel)
  }
  io.cacheBankBusy := cache.io.bankBusy
  io.cacheClientOutstanding := cache.io.clientOutstanding
  io.cacheHits := cache.io.hitCount
  io.cacheMisses := cache.io.missCount
  io.cacheRefills := cache.io.refillCount
}
