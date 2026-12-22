package trapezoid

import spinal.core._
import spinal.lib._

/** Bitmask fiber with values packed in increasing coordinate order. */
case class CompressedFiber(cfg: TrapezoidConfig) extends Bundle {
  val valid = Bool()
  val tag = UInt(cfg.coordinateWidth bits)
  val mask = Bits(cfg.fiberWidth bits)
  val values = Vec(SInt(cfg.dataWidth bits), cfg.fiberWidth)
}

case class TrIpPayload(cfg: TrapezoidConfig) extends Bundle {
  val a = Vec(CompressedFiber(cfg), cfg.maxFibers)
  val b = Vec(CompressedFiber(cfg), cfg.maxFibers)
  // Elaboration-time fields: old command ABIs are unchanged.
  val aControls = if (cfg.externalBenesControl) Bits(cfg.benesControlWidth bits) else null
  val bControls = if (cfg.externalBenesControl) Bits(cfg.benesControlWidth bits) else null
}

/** A nonzero retained in a PE-row A register for Gustavson modes. */
case class GustavsonA(cfg: TrapezoidConfig) extends Bundle {
  val valid = Bool()
  val row = UInt(cfg.coordinateWidth bits)
  val k = UInt(cfg.coordinateWidth bits)
  val value = SInt(cfg.dataWidth bits)
}

/** A B-row element delivered by a local-buffer/cache scheduler.
  * `aIndex` is the routing metadata selecting the matching stationary A value.
  */
case class GustavsonB(cfg: TrapezoidConfig) extends Bundle {
  val valid = Bool()
  val aIndex = UInt(cfg.aRegisterIndexWidth bits)
  val k = UInt(cfg.coordinateWidth bits)
  val column = UInt(cfg.coordinateWidth bits)
  val value = SInt(cfg.dataWidth bits)
}

case class GustavsonPayload(cfg: TrapezoidConfig) extends Bundle {
  val a = Vec(GustavsonA(cfg), cfg.macLanes)
  val b = Vec(GustavsonB(cfg), cfg.cacheLineWords)
}

case class PERowCommand(cfg: TrapezoidConfig) extends Bundle {
  val mode = TrapezoidDataflow()
  val endOfTile = Bool()
  /** Preserved through the PE row so outer Gustavson clients can reorder
    * multiple responses without relying on response timing. */
  val responseTag = UInt(cfg.responseTagWidth bits)
  val trip = TrIpPayload(cfg)
  val gustavson = GustavsonPayload(cfg)
}

/** The mutually exclusive operand formats share the descriptor FIFO bits. */
case class StoredPERowCommand(cfg: TrapezoidConfig) extends Bundle {
  val mode = TrapezoidDataflow()
  val endOfTile = Bool()
  val responseTag = UInt(cfg.responseTagWidth bits)
  private val tripWidth = 2 * cfg.maxFibers *
    (1 + cfg.coordinateWidth + cfg.fiberWidth + cfg.fiberWidth * cfg.dataWidth) +
    (if (cfg.externalBenesControl) 2 * cfg.benesControlWidth else 0)
  private val gustWidth = cfg.macLanes * (1 + 2 * cfg.coordinateWidth + cfg.dataWidth) +
    cfg.cacheLineWords * (1 + cfg.aRegisterIndexWidth +
      2 * cfg.coordinateWidth + cfg.dataWidth)
  val operands = Bits(scala.math.max(tripWidth, gustWidth) bits)
}

class PERowCommandFifo(cfg: TrapezoidConfig) extends Component {
  val io = new Bundle {
    val push = slave(Stream(PERowCommand(cfg)))
    val pop = master(Stream(PERowCommand(cfg)))
  }
  private val storedWidth = StoredPERowCommand(cfg).getBitsWidth
  if (storedWidth > 4096) {
    // SpinalHDL 1.7 rejects individual vectors wider than 4096 bits.
    // Split the union word into synchronized slices, retaining four entries
    // and one-cycle first-word latency. There is still one atomic command.
    val sliceWidth = 2048
    val headerIn = Seq(io.push.payload.mode, io.push.payload.endOfTile,
      io.push.payload.responseTag).flatMap(_.flatten)
    val headerOut = Seq(io.pop.payload.mode, io.pop.payload.endOfTile,
      io.pop.payload.responseTag).flatMap(_.flatten)
    val headerWidth = headerIn.map(_.getBitsWidth).sum
    def packedSlice(fields: Seq[BaseType], offset: Int, width: Int): Bits = {
      var position = 0
      val pieces = fields.flatMap { field =>
        val from = scala.math.max(offset, position)
        val until = scala.math.min(offset + width, position + field.getBitsWidth)
        val piece = if (from < until)
          Some(field.asBits(until - position - 1 downto from - position)) else None
        position += field.getBitsWidth
        piece
      }
      val used = pieces.map(_.getBitsWidth).sum
      val padded = (if (used < width) Seq(B(0, width - used bits)) else Seq.empty) ++ pieces.reverse
      padded.reduce(_ ## _)
    }
    val slices = (0 until storedWidth by sliceWidth).map { offset =>
      val width = scala.math.min(sliceWidth, storedWidth - offset)
      new StreamFifoLowLatency(Bits(width bits), depth = 4, latency = 1, useVec = false)
    }
    val ipMode = io.push.payload.mode === TrapezoidDataflow.DenseIp ||
      io.push.payload.mode === TrapezoidDataflow.TrIp
    val allReady = slices.map(_.io.push.ready).reduce(_ && _)
    val allValid = slices.map(_.io.pop.valid).reduce(_ && _)
    io.push.ready := allReady
    io.pop.valid := allValid
    for ((fifo, index) <- slices.zipWithIndex) {
      fifo.io.push.valid := io.push.valid && allReady
      fifo.io.pop.ready := io.pop.ready && allValid
      fifo.io.push.payload := Mux(ipMode,
        packedSlice(headerIn ++ io.push.payload.trip.flatten, index * sliceWidth, fifo.io.push.payload.getWidth),
        packedSlice(headerIn ++ io.push.payload.gustavson.flatten, index * sliceWidth, fifo.io.push.payload.getWidth))
    }
    def unpack(fields: Seq[BaseType], start: Int): Unit = {
      var offset = start
      for (field <- fields) {
        var copied = 0
        val pieces = scala.collection.mutable.ArrayBuffer.empty[Bits]
        while (copied < field.getBitsWidth) {
          val absolute = offset + copied
          val word = slices(absolute / sliceWidth).io.pop.payload
          val low = absolute % sliceWidth
          val width = scala.math.min(field.getBitsWidth - copied, word.getWidth - low)
          pieces += word(low + width - 1 downto low)
          copied += width
        }
        field.assignFromBits(pieces.reverse.reduce(_ ## _))
        offset += field.getBitsWidth
      }
    }
    unpack(headerOut, 0)
    unpack(io.pop.payload.trip.flatten, headerWidth)
    unpack(io.pop.payload.gustavson.flatten, headerWidth)
  } else {
    val fifo = new StreamFifoLowLatency(
      StoredPERowCommand(cfg), depth = 4, latency = 1, useVec = false)
    fifo.io.push.valid := io.push.valid
    io.push.ready := fifo.io.push.ready
    fifo.io.push.payload.mode := io.push.payload.mode
    fifo.io.push.payload.endOfTile := io.push.payload.endOfTile
    fifo.io.push.payload.responseTag := io.push.payload.responseTag
    val ipMode = io.push.payload.mode === TrapezoidDataflow.DenseIp ||
      io.push.payload.mode === TrapezoidDataflow.TrIp
    fifo.io.push.payload.operands := Mux(ipMode,
      io.push.payload.trip.asBits.resize(fifo.io.push.payload.operands.getWidth),
      io.push.payload.gustavson.asBits.resize(fifo.io.push.payload.operands.getWidth))
    io.pop.valid := fifo.io.pop.valid
    fifo.io.pop.ready := io.pop.ready
    io.pop.payload.mode := fifo.io.pop.payload.mode
    io.pop.payload.endOfTile := fifo.io.pop.payload.endOfTile
    io.pop.payload.responseTag := fifo.io.pop.payload.responseTag
    // Only the branch selected by mode is observable in the PE datapath.
    // Decoding both views avoids wide zeroing muxes for the inactive branch.
    io.pop.payload.trip.assignFromBits(
      fifo.io.pop.payload.operands.resize(io.pop.payload.trip.getBitsWidth))
    io.pop.payload.gustavson.assignFromBits(
      fifo.io.pop.payload.operands.resize(io.pop.payload.gustavson.getBitsWidth))
  }
}

case class MatrixResult(cfg: TrapezoidConfig) extends Bundle {
  val valid = Bool()
  val row = UInt(cfg.coordinateWidth bits)
  val column = UInt(cfg.coordinateWidth bits)
  val value = SInt(cfg.accumulatorWidth bits)
  val endOfTile = Bool()
}

/** One PE-local writeback line containing coordinate-ordered results. */
case class MatrixResultLine(cfg: TrapezoidConfig) extends Bundle {
  val count = UInt(log2Up(cfg.cacheLineWords + 1) bits)
  val results = Vec(MatrixResult(cfg), cfg.cacheLineWords)
  val endOfTile = Bool()
}

case class PERowResponse(cfg: TrapezoidConfig) extends Bundle {
  val mode = TrapezoidDataflow()
  val responseTag = UInt(cfg.responseTagWidth bits)
  val overflow = Bool()
  val selectedColumns = UInt(log2Up(cfg.maxFibers + 1) bits)
  val effectualMacs = UInt(cfg.matchCountWidth bits)
  val count = UInt(cfg.outputCountWidth bits)
  val results = Vec(MatrixResult(cfg), cfg.outputLanes)
  val destinationBank = Vec(UInt(cfg.localBankIndexWidth bits), cfg.outputLanes)
  val destinationWordOffset =
    Vec(UInt(cfg.localWordIndexWidth bits), cfg.outputLanes)
}

case class IntersectionRoute(cfg: TrapezoidConfig) extends Bundle {
  val valid = Bool()
  val aFiber = UInt(cfg.fiberIndexWidth bits)
  val bFiber = UInt(cfg.fiberIndexWidth bits)
  val coordinate = if (!cfg.foldMfiu) UInt(cfg.fiberValueIndexWidth bits) else null
  val aValueIndex = if (!cfg.foldMfiu) UInt(cfg.fiberValueIndexWidth bits) else null
  val bValueIndex = if (!cfg.foldMfiu) UInt(cfg.fiberValueIndexWidth bits) else null
  val aSourceIndex = UInt(cfg.macLaneIndexWidth bits)
  val bSourceIndex = UInt(cfg.macLaneIndexWidth bits)
}

case class LocalBufferWrite(cfg: TrapezoidConfig) extends Bundle {
  val address = UInt(cfg.localAddressWidth bits)
  val data = Bits(cfg.localLineWidth bits)
  val mask = Bits(cfg.localLineBytes bits)
}

/** Scheduler-facing port of one PE row's four-bank local SRAM. */
case class LocalBufferBus(cfg: TrapezoidConfig) extends Bundle with IMasterSlave {
  val writes = Vec(Flow(LocalBufferWrite(cfg)), cfg.localBanks)
  val readCommands = Vec(Flow(UInt(cfg.localAddressWidth bits)), cfg.localBanks)
  val readResponses = Vec(Flow(Bits(cfg.localLineWidth bits)), cfg.localBanks)

  override def asMaster(): Unit = {
    writes.foreach(master(_))
    readCommands.foreach(master(_))
    readResponses.foreach(slave(_))
  }
}

case class IndexedFiber(cfg: TrapezoidConfig, indexWidth: Int) extends Bundle {
  val index = UInt(indexWidth bits)
  val fiber = CompressedFiber(cfg)
}

case class TrIpTileStart(tileCfg: TrIpTileConfig) extends Bundle {
  /** DenseIp and TrIp share the bitmask/IP tile scheduler.  The caller chooses
    * the mode explicitly; operand density does not alter it.
    */
  val mode = TrapezoidDataflow()
  val rowCount = UInt(tileCfg.rowCountWidth bits)
  val columnCount = UInt(tileCfg.columnCountWidth bits)
  /** firstKTile resets C; lastKTile emits C.  Intermediate tiles only add
    * their partial sums, allowing K to exceed one fiber.
    */
  val firstKTile = Bool()
  val lastKTile = Bool()
}

case class TrIpMatrixDescriptor(matrixCfg: TrIpMatrixConfig) extends Bundle {
  /** Mode is selected explicitly for each K tile and reused across all M/N tiles. */
  val modes = Vec(TrapezoidDataflow(), matrixCfg.maxKTiles)
  val rowCount = UInt(matrixCfg.rowCountWidth bits)
  val columnCount = UInt(matrixCfg.columnCountWidth bits)
  val kTileCount = UInt(matrixCfg.kTileCountWidth bits)
}

case class MatrixDescriptorResult(cfg: TrapezoidConfig) extends Bundle {
  val element = MatrixResult(cfg)
  val endOfMatrix = Bool()
}

case class CacheReadRequest(cacheCfg: CacheConfig) extends Bundle {
  val address = UInt(cacheCfg.addressWidth bits)
  val requestId = UInt(cacheCfg.requestIdWidth bits)
}

case class CacheReadResponse(cacheCfg: CacheConfig) extends Bundle {
  val requestId = UInt(cacheCfg.requestIdWidth bits)
  val data = Bits(cacheCfg.lineWidth bits)
  /** False means this response required a refill before it could complete. */
  val wasHit = Bool()
  val error = Bool()
}

case class CacheRefillRequest(cacheCfg: CacheConfig) extends Bundle {
  val bank = UInt(cacheCfg.bankIndexWidth bits)
  val address = UInt(cacheCfg.addressWidth bits)
}

case class CacheRefillResponse(cacheCfg: CacheConfig) extends Bundle {
  val bank = UInt(cacheCfg.bankIndexWidth bits)
  val address = UInt(cacheCfg.addressWidth bits)
  val data = Bits(cacheCfg.lineWidth bits)
  val error = Bool()
}

case class FiberCacheReadCommand(
    fiberCacheCfg: FiberCacheConfig,
    indexWidth: Int
) extends Bundle {
  val address = UInt(fiberCacheCfg.cache.addressWidth bits)
  val index = UInt(indexWidth bits)
}

case class FiberCacheReadResult(
    fiberCacheCfg: FiberCacheConfig,
    indexWidth: Int
) extends Bundle {
  val index = UInt(indexWidth bits)
  val fiber = CompressedFiber(fiberCacheCfg.core)
  val error = Bool()
}

case class TrIpMatrixFiberLoad(
    matrixCfg: TrIpMatrixConfig,
    cacheCfg: CacheConfig
) extends Bundle {
  val aBaseAddress = UInt(cacheCfg.addressWidth bits)
  val bBaseAddress = UInt(cacheCfg.addressWidth bits)
  val rowBase = UInt(matrixCfg.rowCountWidth bits)
  val columnBase = UInt(matrixCfg.columnCountWidth bits)
  val kTileIndex = UInt(matrixCfg.kTileIndexWidth bits)
  val rowCount = UInt(matrixCfg.tile.rowCountWidth bits)
  val columnCount = UInt(matrixCfg.tile.columnCountWidth bits)
}

case class CachedTrIpMatrixDescriptor(
    matrixCfg: TrIpMatrixConfig,
    cacheCfg: CacheConfig
) extends Bundle {
  val matrix = TrIpMatrixDescriptor(matrixCfg)
  val aBaseAddress = UInt(cacheCfg.addressWidth bits)
  val bBaseAddress = UInt(cacheCfg.addressWidth bits)
}

case class IndexedGustavsonA(cfg: TrapezoidConfig) extends Bundle {
  val groupId = Bool()
  val index = UInt(cfg.aRegisterIndexWidth bits)
  val element = GustavsonA(cfg)
}

case class GustavsonStart() extends Bundle {
  /** The caller selects the execution policy explicitly. */
  val mode = TrapezoidDataflow()
  val groupId = Bool()
}

case class TrGsB(cfg: TrapezoidConfig) extends Bundle {
  val valid = Bool()
  val k = UInt(cfg.coordinateWidth bits)
  val column = UInt(cfg.coordinateWidth bits)
  val value = SInt(cfg.dataWidth bits)
}

case class TrGsCommand(cfg: TrapezoidConfig) extends Bundle {
  val mode = TrapezoidDataflow()
  val endOfTile = Bool()
  val a = GustavsonA(cfg)
  val b = Vec(TrGsB(cfg), cfg.cacheLineWords)
}

/** Fetch one fixed-width B-row region for one stationary Gustavson A value.
  * The caller selects TrGT or TrGS explicitly, independently of valid density.
  */
case class CachedGustavsonBRowCommand(gustCfg: GustavsonCacheConfig) extends Bundle {
  private val cfg = gustCfg.tile.core

  val mode = TrapezoidDataflow()
  val endOfTile = Bool()
  val aRowLength = UInt((cfg.coordinateWidth + 1) bits)
  val aIndex = UInt(cfg.aRegisterIndexWidth bits)
  val a = GustavsonA(cfg)
  val bBaseAddress = UInt(gustCfg.cache.addressWidth bits)
  val lineCount = UInt(gustCfg.lineCountWidth bits)
}

/** One software-visible descriptor for all four Trapezoid dataflows.
  *
  * DenseIp/TrIp use the fixed-width fiber regions. TrGT/TrGS use CSR A rows;
  * every A entry selects a B-row descriptor containing its packed cache-line
  * region. C is written as one coordinate/value record per DMA line.
  */
case class UnifiedMatrixDescriptor(systemCfg: EndToEndSystemConfig) extends Bundle {
  private val matrixCfg = systemCfg.matrix
  private val cacheCfg = systemCfg.cache

  val mode = TrapezoidDataflow()
  val rowCount = UInt(matrixCfg.rowCountWidth bits)
  val columnCount = UInt(matrixCfg.columnCountWidth bits)
  val kTileCount = UInt(matrixCfg.kTileCountWidth bits)

  val ipABaseAddress = UInt(cacheCfg.addressWidth bits)
  val ipBBaseAddress = UInt(cacheCfg.addressWidth bits)

  val csrRowPointerBase = UInt(cacheCfg.addressWidth bits)
  val csrAEntryBase = UInt(cacheCfg.addressWidth bits)
  val csrBRowDescriptorBase = UInt(cacheCfg.addressWidth bits)

  val cBaseAddress = UInt(cacheCfg.addressWidth bits)
}

/** One cache-line write issued by the result DMA. */
case class DmaWriteRequest(cacheCfg: CacheConfig) extends Bundle {
  val address = UInt(cacheCfg.addressWidth bits)
  val data = Bits(cacheCfg.lineWidth bits)
  val mask = Bits((cacheCfg.lineWidth / 8) bits)
}

/** Completion for one result DMA write.
  * Multiple writes may be outstanding, but responses remain request-ordered.
  */
case class DmaWriteResponse(cacheCfg: CacheConfig) extends Bundle {
  val address = UInt(cacheCfg.addressWidth bits)
  val error = Bool()
}
