package trapezoid

import spinal.core._
import spinal.lib._

/** Control path for four independent TrGT queues in a PE-local buffer.
  *
  * Storage is deliberately external so the queue can use the same physical
  * banks as TrIP. Each subrow owns one bank. One prefetched element per bank
  * keeps Stream payloads stable under backpressure while preserving one pop
  * per subrow and cycle, as required by TrGT.
  */
class BankedGustavsonBFifoCore(cfg: TrapezoidConfig, depth: Int)
    extends Component {
  private val pointerWidth = scala.math.max(1, log2Up(depth))
  private val countWidth = log2Up(depth + 1)
  private val recordWidth = 1 + cfg.aRegisterIndexWidth +
    2 * cfg.coordinateWidth + cfg.dataWidth
  require(depth <= cfg.localDepthPerBank)
  require(recordWidth <= cfg.localLineWidth,
    "one local-buffer line must hold one packed TrGT B element")

  val io = new Bundle {
    val clear = in Bool()
    val active = in Bool()
    val storage = master(LocalBufferBus(cfg))
    val pushes = Vec(slave(Stream(GustavsonB(cfg))), cfg.localBanks)
    val pops = Vec(master(Stream(GustavsonB(cfg))), cfg.localBanks)
    val occupancy = out Vec(UInt(countWidth bits), cfg.localBanks)
  }

  val readPointers = Vec((0 until cfg.localBanks).map(_ =>
    Reg(UInt(pointerWidth bits)) init 0))
  val writePointers = Vec((0 until cfg.localBanks).map(_ =>
    Reg(UInt(pointerWidth bits)) init 0))
  val occupancies = Vec((0 until cfg.localBanks).map(_ =>
    Reg(UInt(countWidth bits)) init 0))
  val storedCounts = Vec((0 until cfg.localBanks).map(_ =>
    Reg(UInt(countWidth bits)) init 0))
  val outputValids = Vec((0 until cfg.localBanks).map(_ => RegInit(False)))
  val previousActive = RegNext(io.active) init True
  val deactivated = previousActive && !io.active

  for (bank <- 0 until cfg.localBanks) {
    io.pushes(bank).ready := !io.clear && io.active &&
      occupancies(bank) =/= depth
    io.pops(bank).valid := !io.clear && io.active && outputValids(bank)
    io.pops(bank).payload.assignFromBits(
      io.storage.readResponses(bank).payload(
        recordWidth - 1 downto 0))
    io.occupancy(bank) := occupancies(bank)

    val writeData = Bits(cfg.localLineWidth bits)
    writeData := 0
    writeData(recordWidth - 1 downto 0) := io.pushes(bank).payload.asBits
    io.storage.writes(bank).valid := io.pushes(bank).fire
    io.storage.writes(bank).payload.address :=
      writePointers(bank).resize(cfg.localAddressWidth)
    io.storage.writes(bank).payload.data := writeData
    io.storage.writes(bank).payload.mask.setAll()

    val issueRead = !io.clear && io.active && storedCounts(bank) =/= 0 &&
      (!outputValids(bank) || io.pops(bank).fire)
    io.storage.readCommands(bank).valid := issueRead
    io.storage.readCommands(bank).payload :=
      readPointers(bank).resize(cfg.localAddressWidth)

    when(io.pushes(bank).fire) {
      when(writePointers(bank) === depth - 1) { writePointers(bank) := 0 }
        .otherwise { writePointers(bank) := writePointers(bank) + 1 }
    }
    when(issueRead) {
      when(readPointers(bank) === depth - 1) { readPointers(bank) := 0 }
        .otherwise { readPointers(bank) := readPointers(bank) + 1 }
    }

    switch(io.pushes(bank).fire ## issueRead) {
      is(B"10") { storedCounts(bank) := storedCounts(bank) + 1 }
      is(B"01") { storedCounts(bank) := storedCounts(bank) - 1 }
    }
    outputValids(bank) :=
      (outputValids(bank) && !io.pops(bank).fire) || issueRead

    switch(io.pushes(bank).fire ## io.pops(bank).fire) {
      is(B"10") { occupancies(bank) := occupancies(bank) + 1 }
      is(B"01") { occupancies(bank) := occupancies(bank) - 1 }
    }

    when(io.clear || deactivated) {
      readPointers(bank) := 0
      writePointers(bank) := 0
      occupancies(bank) := 0
      storedCounts(bank) := 0
      outputValids(bank) := False
    }
  }
}

/** K independent B-row streams packed into each physical local-buffer bank.
  *
  * Every stationary A value owns a virtual FIFO.  One elastic head register
  * per virtual FIFO exposes all K candidates to a minimum-coordinate selector,
  * while the remaining entries share the bank SRAM.  The physical bank still
  * performs at most one read and one write per cycle.
  */
class BankedGustavsonBMergeFifoCore(cfg: TrapezoidConfig) extends Component {
  private val sourcesPerBank = cfg.macLanesPerSubrow
  private val sourceIndexWidth = scala.math.max(1, log2Up(sourcesPerBank))
  private val depthPerSource = cfg.localDepthPerBank / sourcesPerBank
  private val pointerWidth = scala.math.max(1, log2Up(depthPerSource))
  private val sourceCountWidth = log2Up(depthPerSource + 1)
  private val bankCountWidth = log2Up(cfg.localDepthPerBank + 1)
  private val recordWidth = GustavsonB(cfg).getBitsWidth
  require((sourcesPerBank & (sourcesPerBank - 1)) == 0,
    "TrGT virtual source count must be a power of two")
  require(cfg.localDepthPerBank % sourcesPerBank == 0)
  require(depthPerSource >= 2,
    "each TrGT B-row stream needs at least two local-buffer entries")
  require(recordWidth <= cfg.localLineWidth)

  val io = new Bundle {
    val clear = in Bool()
    val active = in Bool()
    // A short B stream must be allowed to drain before the whole packed group
    // closes, otherwise a longer sibling can fill its SRAM partition while the
    // radix-K selector waits forever for the already exhausted source.
    val sourceClosed = in Vec(Bits(sourcesPerBank bits), cfg.localBanks)
    val sourceActive = in Vec(Bits(sourcesPerBank bits), cfg.localBanks)
    val storage = master(LocalBufferBus(cfg))
    val pushes = Vec(slave(Stream(GustavsonB(cfg))), cfg.localBanks)
    val pops = Vec(master(Stream(GustavsonB(cfg))), cfg.localBanks)
    val occupancy = out Vec(UInt(bankCountWidth bits), cfg.localBanks)
  }

  val readPointers = Vec((0 until cfg.localBanks).map(_ =>
    Vec((0 until sourcesPerBank).map(_ =>
      Reg(UInt(pointerWidth bits)) init 0))))
  val writePointers = Vec((0 until cfg.localBanks).map(_ =>
    Vec((0 until sourcesPerBank).map(_ =>
      Reg(UInt(pointerWidth bits)) init 0))))
  val storedCounts = Vec((0 until cfg.localBanks).map(_ =>
    Vec((0 until sourcesPerBank).map(_ =>
      Reg(UInt(sourceCountWidth bits)) init 0))))
  val totalCounts = Vec((0 until cfg.localBanks).map(_ =>
    Vec((0 until sourcesPerBank).map(_ =>
      Reg(UInt(sourceCountWidth bits)) init 0))))
  val headValids = Vec((0 until cfg.localBanks).map(_ =>
    Vec((0 until sourcesPerBank).map(_ => RegInit(False)))))
  val headPayloads = Vec((0 until cfg.localBanks).map(_ =>
    Vec((0 until sourcesPerBank).map(_ => Reg(GustavsonB(cfg))))))
  val readPending = Vec((0 until cfg.localBanks).map(_ => RegInit(False)))
  val readSource = Vec((0 until cfg.localBanks).map(_ =>
    Reg(UInt(sourceIndexWidth bits)) init 0))
  val previousActive = RegNext(io.active) init True
  val deactivated = previousActive && !io.active

  def physicalAddress(source: UInt, pointer: UInt): UInt =
    (source.resize(cfg.localAddressWidth) * depthPerSource +
      pointer.resize(cfg.localAddressWidth)).resized

  for (bank <- 0 until cfg.localBanks) {
    val pushSource = UInt(sourceIndexWidth bits)
    if (sourcesPerBank == 1) {
      pushSource := 0
    } else {
      pushSource := io.pushes(bank).payload.aIndex(
        sourceIndexWidth - 1 downto 0)
    }
    val pushHasSpace = Bool()
    val pushWritePointer = UInt(pointerWidth bits)
    pushHasSpace := False
    pushWritePointer := 0
    for (source <- 0 until sourcesPerBank) {
      when(pushSource === source) {
        pushHasSpace := totalCounts(bank)(source) =/=
          U(depthPerSource, sourceCountWidth bits)
        pushWritePointer := writePointers(bank)(source)
      }
    }
    io.pushes(bank).ready := !io.clear && io.active && pushHasSpace

    val selectedValid = Bool()
    val selectedSource = UInt(sourceIndexWidth bits)
    val selectedPayload = GustavsonB(cfg)
    selectedValid := False
    selectedSource := 0
    selectedPayload := GustavsonB(cfg).getZero
    val sourceWins = Vec(Bool(), sourcesPerBank)
    for (source <- 0 until sourcesPerBank) {
      val candidate = io.sourceActive(bank)(source) && headValids(bank)(source)
      val earlierCandidate = (0 until sourcesPerBank).map { other =>
        val lower = headPayloads(bank)(other).column <
          headPayloads(bank)(source).column
        val sameEarlier = if (other < source)
          headPayloads(bank)(other).column === headPayloads(bank)(source).column
        else False
        io.sourceActive(bank)(other) && headValids(bank)(other) &&
          (lower || sameEarlier)
      }.reduce(_ || _)
      sourceWins(source) := candidate && !earlierCandidate
      when(sourceWins(source)) {
        selectedValid := True
        selectedSource := source
        selectedPayload := headPayloads(bank)(source)
      }
    }

    val everySourceReady = (0 until sourcesPerBank).map { source =>
      !io.sourceActive(bank)(source) || headValids(bank)(source) ||
        (io.sourceClosed(bank)(source) &&
          totalCounts(bank)(source) === 0)
    }.reduce(_ && _)
    io.pops(bank).valid := !io.clear && io.active && everySourceReady &&
      selectedValid
    io.pops(bank).payload := selectedPayload
    val popFire = io.pops(bank).fire

    val refillValid = Bool()
    val refillSource = UInt(sourceIndexWidth bits)
    val refillChoices = Vec(Bool(), sourcesPerBank)
    for (source <- 0 until sourcesPerBank) {
      val earlierMissing = if (source == 0) False else
        (0 until source).map { earlier =>
          !headValids(bank)(earlier) && storedCounts(bank)(earlier) =/= 0
        }.reduce(_ || _)
      refillChoices(source) := !headValids(bank)(source) &&
        storedCounts(bank)(source) =/= 0 && !earlierMissing
    }
    refillValid := refillChoices.asBits.orR
    refillSource := 0
    for (source <- 0 until sourcesPerBank) {
      when(refillChoices(source)) { refillSource := source }
    }
    val issueRead = !io.clear && io.active && !readPending(bank) &&
      refillValid
    val refillReadPointer = UInt(pointerWidth bits)
    refillReadPointer := 0
    for (source <- 0 until sourcesPerBank) {
      when(refillSource === source) {
        refillReadPointer := readPointers(bank)(source)
      }
    }
    io.storage.readCommands(bank).valid := issueRead
    io.storage.readCommands(bank).payload :=
      physicalAddress(refillSource, refillReadPointer)

    val writeData = Bits(cfg.localLineWidth bits)
    writeData := 0
    writeData(recordWidth - 1 downto 0) := io.pushes(bank).payload.asBits
    io.storage.writes(bank).valid := io.pushes(bank).fire
    io.storage.writes(bank).payload.address :=
      physicalAddress(pushSource, pushWritePointer)
    io.storage.writes(bank).payload.data := writeData
    io.storage.writes(bank).payload.mask.setAll()

    when(io.pushes(bank).fire) {
      for (source <- 0 until sourcesPerBank) {
        when(pushSource === source) {
          when(writePointers(bank)(source) === depthPerSource - 1) {
            writePointers(bank)(source) := 0
          } otherwise {
            writePointers(bank)(source) := writePointers(bank)(source) + 1
          }
        }
      }
    }
    when(issueRead) {
      readPending(bank) := True
      readSource(bank) := refillSource
      for (source <- 0 until sourcesPerBank) {
        when(refillSource === source) {
          when(readPointers(bank)(source) === depthPerSource - 1) {
            readPointers(bank)(source) := 0
          } otherwise {
            readPointers(bank)(source) := readPointers(bank)(source) + 1
          }
        }
      }
    }
    when(io.storage.readResponses(bank).valid && readPending(bank)) {
      for (source <- 0 until sourcesPerBank) {
        when(readSource(bank) === source) {
          headPayloads(bank)(source).assignFromBits(
            io.storage.readResponses(bank).payload(recordWidth - 1 downto 0))
          headValids(bank)(source) := True
        }
      }
      readPending(bank) := False
    }
    when(popFire) {
      for (source <- 0 until sourcesPerBank) {
        when(selectedSource === source) { headValids(bank)(source) := False }
      }
    }

    for (source <- 0 until sourcesPerBank) {
      val pushesSource = io.pushes(bank).fire && pushSource === source
      val readsSource = issueRead && refillSource === source
      val popsSource = popFire && selectedSource === source
      switch(pushesSource ## readsSource) {
        is(B"10") { storedCounts(bank)(source) :=
          storedCounts(bank)(source) + 1 }
        is(B"01") { storedCounts(bank)(source) :=
          storedCounts(bank)(source) - 1 }
      }
      switch(pushesSource ## popsSource) {
        is(B"10") { totalCounts(bank)(source) :=
          totalCounts(bank)(source) + 1 }
        is(B"01") { totalCounts(bank)(source) :=
          totalCounts(bank)(source) - 1 }
      }
    }

    io.occupancy(bank) := (0 until sourcesPerBank)
      .map(source => totalCounts(bank)(source).resize(bankCountWidth))
      .reduce(_ + _).resized

    when(io.clear || deactivated) {
      readPending(bank) := False
      for (source <- 0 until sourcesPerBank) {
        readPointers(bank)(source) := 0
        writePointers(bank)(source) := 0
        storedCounts(bank)(source) := 0
        totalCounts(bank)(source) := 0
        headValids(bank)(source) := False
      }
    }
  }
}

/** Backward-compatible standalone FIFO with an internally shared SRAM.
  *
  * TrIP can own the SRAM through `tripBuffer`; TrGT queue state is discarded
  * whenever ownership changes.
  */
class BankedGustavsonBFifo(cfg: TrapezoidConfig, depth: Int) extends Component {
  private val countWidth = log2Up(depth + 1)

  val io = new Bundle {
    val clear = in Bool()
    val owner = in(LocalBufferOwner())
    val tripBuffer = slave(LocalBufferBus(cfg))
    val pushes = Vec(slave(Stream(GustavsonB(cfg))), cfg.localBanks)
    val pops = Vec(master(Stream(GustavsonB(cfg))), cfg.localBanks)
    val occupancy = out Vec(UInt(countWidth bits), cfg.localBanks)
  }

  val storage = new ModeSharedLocalBuffer(cfg)
  val core = new BankedGustavsonBFifoCore(cfg, depth)
  storage.io.owner := io.owner
  core.io.clear := io.clear
  core.io.active := io.owner === LocalBufferOwner.Gustavson

  for (bank <- 0 until cfg.localBanks) {
    storage.io.trip.writes(bank) := io.tripBuffer.writes(bank)
    storage.io.trip.readCommands(bank) := io.tripBuffer.readCommands(bank)
    io.tripBuffer.readResponses(bank) := storage.io.trip.readResponses(bank)

    storage.io.gustavson.writes(bank) := core.io.storage.writes(bank)
    storage.io.gustavson.readCommands(bank) :=
      core.io.storage.readCommands(bank)
    core.io.storage.readResponses(bank) :=
      storage.io.gustavson.readResponses(bank)

    core.io.pushes(bank).valid := io.pushes(bank).valid
    core.io.pushes(bank).payload := io.pushes(bank).payload
    io.pushes(bank).ready := core.io.pushes(bank).ready
    io.pops(bank).valid := core.io.pops(bank).valid
    io.pops(bank).payload := core.io.pops(bank).payload
    core.io.pops(bank).ready := io.pops(bank).ready
    io.occupancy(bank) := core.io.occupancy(bank)
  }
}

case class TrGtIssue(cfg: TrapezoidConfig) extends Bundle {
  val groupId = Bool()
  val heads = Vec(GustavsonB(cfg), cfg.localBanks)
  val endOfTile = Bool()
}

/** Four-subrow TrGT front end.
  *
  * Each stationary A value owns a B-row FIFO inside its subrow's physical
  * local-buffer bank.  A radix-K head selector merges those virtual streams
  * and issues at most one ordered head per subrow and cycle.
  */
class TrGtSubrowScheduler(
    tileCfg: GustavsonTileConfig,
    externalFifoStorage: Boolean = false,
    externalPe: Boolean = false,
    peFactory: TrapezoidConfig => TrapezoidPERowComponent =
      cfg => new TrapezoidPERow(cfg)
) extends Component {
  private val cfg = tileCfg.core
  private val subrows = cfg.localBanks

  val io = new Bundle {
    val clear = in Bool()
    val aLoad = slave(Stream(IndexedGustavsonA(cfg)))
    val start = slave(Stream(GustavsonStart()))
    val bPush = Vec(slave(Stream(GustavsonB(cfg))), subrows)
    // sourceId is the flattened stationary-A index. groupId is carried by the
    // active GustavsonStart context, so these bits close streams in that group.
    val sourceFinish = in Bits(cfg.macLanes bits)
    val finish = in Bool()
    val result = master(Stream(MatrixResult(cfg)))
    val busy = out Bool()
    val done = out Bool()
    val overflow = out Bool()
    val unsupportedMode = out Bool()
    val trGtDrainActive = out Bool()
    val fifoOccupancy = out Vec(UInt(tileCfg.fifoCountWidth bits), subrows)
    val acceptedBElements = out UInt(32 bits)
    val issuedBElements = out UInt(32 bits)
    val fifoStorageActive = if (externalFifoStorage) in Bool() else null
    val fifoStorage = if (externalFifoStorage)
      master(LocalBufferBus(cfg)) else null
    val peCommand = if (externalPe) master(Stream(PERowCommand(cfg))) else null
    val peResponse = if (externalPe) slave(Stream(PERowResponse(cfg))) else null
    val peTemporalMrnInput = if (externalPe)
      master(Stream(DualModeMrnRequest(cfg))) else null
    val peTemporalMrnOutput = if (externalPe)
      slave(Stream(DualModeMrnResponse(cfg))) else null
  }

  // Keep the stationary A values in the same four logical subrows used by
  // TrGT.  The flattened PERowCommand interface is retained at the PE-row
  // boundary, but the generated storage now follows the paper's temporal
  // organization instead of one monolithic register file.
  private val groupCount = 2
  val aStorage = Vec((0 until groupCount).map(_ =>
    Vec((0 until subrows).map(_ =>
      Vec((0 until cfg.macLanesPerSubrow).map(_ =>
        Reg(GustavsonA(cfg))))))))
  val aLoaded = Vec((0 until groupCount).map(_ =>
    Vec((0 until subrows).map(_ =>
      Vec((0 until cfg.macLanesPerSubrow).map(_ => RegInit(False)))))))
  val aContextPrepared = Vec((0 until groupCount).map(_ => RegInit(False)))
  val runningContext = Reg(Bool()) init False
  val running = RegInit(False)
  val finishSeen = RegInit(False)
  val modeError = RegInit(False)
  val controlDone = RegInit(False)
  val acceptedBElements = Reg(UInt(32 bits)) init 0
  val issuedBElements = Reg(UInt(32 bits)) init 0
  val lastIssuedValid = Vec((0 until subrows).map(_ => RegInit(False)))
  val lastIssuedRow = Vec((0 until subrows).map(_ =>
    Reg(UInt(cfg.coordinateWidth bits)) init 0))
  val lastIssuedColumn = Vec((0 until subrows).map(_ =>
    Reg(UInt(cfg.coordinateWidth bits)) init 0))
  io.acceptedBElements := acceptedBElements
  io.issuedBElements := issuedBElements

  val fifos = new BankedGustavsonBMergeFifoCore(cfg)
  fifos.io.clear := io.clear
  fifos.io.active := (if (externalFifoStorage) io.fifoStorageActive else True)
  for (subrow <- 0 until subrows; source <- 0 until cfg.macLanesPerSubrow) {
    val index = subrow * cfg.macLanesPerSubrow + source
    fifos.io.sourceActive(subrow)(source) :=
      aLoaded(runningContext.asUInt)(subrow)(source) &&
        aStorage(runningContext.asUInt)(subrow)(source).valid
    fifos.io.sourceClosed(subrow)(source) :=
      io.sourceFinish(index) || finishSeen
  }
  if (externalFifoStorage) {
    for (bank <- 0 until cfg.localBanks) {
      io.fifoStorage.writes(bank) := fifos.io.storage.writes(bank)
      io.fifoStorage.readCommands(bank) := fifos.io.storage.readCommands(bank)
      fifos.io.storage.readResponses(bank) :=
        io.fifoStorage.readResponses(bank)
    }
  } else {
    val localStorage = new BankedLocalBuffer(cfg)
    for (bank <- 0 until cfg.localBanks) {
      localStorage.io.bus.writes(bank) := fifos.io.storage.writes(bank)
      localStorage.io.bus.readCommands(bank) :=
        fifos.io.storage.readCommands(bank)
      fifos.io.storage.readResponses(bank) :=
        localStorage.io.bus.readResponses(bank)
    }
  }
  val preloadActive = aContextPrepared.asBits.orR && !finishSeen
  val terminalPending = if (cfg.timingCuts) RegInit(False) else False
  val acceptingPushes = (running || preloadActive) && !terminalPending
  for (subrow <- 0 until subrows) {
    fifos.io.pushes(subrow).valid := io.bPush(subrow).valid && acceptingPushes
    fifos.io.pushes(subrow).payload := io.bPush(subrow).payload
    io.bPush(subrow).ready := fifos.io.pushes(subrow).ready && acceptingPushes
    io.fifoOccupancy(subrow) := Mux(
      fifos.io.occupancy(subrow) > tileCfg.fifoDepthPerSubrow,
      U(tileCfg.fifoDepthPerSubrow, tileCfg.fifoCountWidth bits),
      fifos.io.occupancy(subrow).resized)
  }

  val engine = new GustavsonTileEngine(tileCfg, peFactory,
    externalPe = externalPe)
  engine.io.clear := io.clear
  if (externalPe) {
    io.peCommand.valid := engine.io.peCommand.valid
    io.peCommand.payload := engine.io.peCommand.payload
    engine.io.peCommand.ready := io.peCommand.ready
    engine.io.peResponse.valid := io.peResponse.valid
    engine.io.peResponse.payload := io.peResponse.payload
    io.peResponse.ready := engine.io.peResponse.ready
    io.peTemporalMrnInput << engine.io.peTemporalMrnInput
    engine.io.peTemporalMrnOutput << io.peTemporalMrnOutput
  }
  io.result <> engine.io.result
  io.busy := running || engine.io.busy
  io.done := controlDone || (!running && engine.io.done)
  io.overflow := engine.io.overflow
  io.unsupportedMode := modeError || engine.io.unsupportedMode
  io.trGtDrainActive := engine.io.trGtDrainActive

  val aLoadTargetsInactiveContext =
    io.aLoad.payload.groupId =/= runningContext
  io.aLoad.ready := !io.clear && !io.start.valid &&
    ((!running && !engine.io.busy) || aLoadTargetsInactiveContext)
  when(io.aLoad.fire) {
    when(!aContextPrepared(io.aLoad.payload.groupId.asUInt)) {
      for (group <- 0 until groupCount;
           subrow <- 0 until subrows;
           offset <- 0 until cfg.macLanesPerSubrow) {
        when(io.aLoad.payload.groupId === (if (group == 1) True else False)) {
          aLoaded(group)(subrow)(offset) := False
        }
      }
      aContextPrepared(io.aLoad.payload.groupId.asUInt) := True
    }
    for (group <- 0 until groupCount;
         subrow <- 0 until subrows;
         offset <- 0 until cfg.macLanesPerSubrow) {
      val index = subrow * cfg.macLanesPerSubrow + offset
      when(io.aLoad.payload.groupId === (if (group == 1) True else False) &&
          io.aLoad.payload.index === index) {
        aStorage(group)(subrow)(offset) := io.aLoad.payload.element
        aLoaded(group)(subrow)(offset) := True
      }
    }
  }

  io.start.ready := !io.clear && !running && !engine.io.busy && !io.aLoad.valid
  when(io.start.fire) {
    controlDone := False
    acceptedBElements := 0
    issuedBElements := 0
    lastIssuedValid.foreach(_ := False)
    runningContext := io.start.payload.groupId
    when(!aContextPrepared(io.start.payload.groupId.asUInt)) {
      for (group <- 0 until groupCount;
           subrow <- 0 until subrows;
           offset <- 0 until cfg.macLanesPerSubrow) {
        when(io.start.payload.groupId === (if (group == 1) True else False)) {
          aLoaded(group)(subrow)(offset) := False
        }
      }
      aContextPrepared(io.start.payload.groupId.asUInt) := True
    }
    modeError := io.start.payload.mode =/= TrapezoidDataflow.TrGt
    when(io.start.payload.mode === TrapezoidDataflow.TrGt) {
      running := True
      finishSeen := io.finish
    } otherwise {
      controlDone := True
    }
  }
  when(running && io.finish) { finishSeen := True }

  val acceptedBits = Bits(subrows bits)
  val issuedBits = Bits(subrows bits)
  for (subrow <- 0 until subrows) {
    acceptedBits(subrow) := io.bPush(subrow).fire
    issuedBits(subrow) := fifos.io.pops(subrow).fire
  }
  val acceptedThisCycle = CountOne(acceptedBits).resize(32)
  when(acceptedThisCycle =/= 0) {
    acceptedBElements := acceptedBElements + acceptedThisCycle
  }

  val subrowActive = Vec(Bool(), subrows)
  val subrowClosed = Vec(Bool(), subrows)
  val subrowBaseRow = Vec(UInt(cfg.coordinateWidth bits), subrows)
  val subrowHeadRow = Vec(UInt(cfg.coordinateWidth bits), subrows)
  for (subrow <- 0 until subrows) {
    val activeSources = (0 until cfg.macLanesPerSubrow).map { source =>
      aLoaded(runningContext.asUInt)(subrow)(source) &&
        aStorage(runningContext.asUInt)(subrow)(source).valid
    }
    subrowActive(subrow) := activeSources.reduce(_ || _)
    subrowBaseRow(subrow) := 0
    for (source <- (0 until cfg.macLanesPerSubrow).reverse) {
      when(activeSources(source)) {
        subrowBaseRow(subrow) :=
          aStorage(runningContext.asUInt)(subrow)(source).row
      }
    }
    subrowClosed(subrow) := (0 until cfg.macLanesPerSubrow).map { source =>
      val index = subrow * cfg.macLanesPerSubrow + source
      !activeSources(source) || io.sourceFinish(index) || finishSeen
    }.reduce(_ && _) && fifos.io.occupancy(subrow) === 0
    subrowHeadRow(subrow) := 0
    for (source <- 0 until cfg.macLanesPerSubrow) {
      when(fifos.io.pops(subrow).payload.aIndex ===
          subrow * cfg.macLanesPerSubrow + source) {
        subrowHeadRow(subrow) :=
          aStorage(runningContext.asUInt)(subrow)(source).row
      }
    }
  }

  val anyFifoValid = fifos.io.pops.map(_.valid).reduce(_ || _)
  val selectedRow = UInt(cfg.coordinateWidth bits)
  val selectedColumn = UInt(cfg.coordinateWidth bits)
  val selectedValid = Bool()
  selectedRow := 0
  selectedColumn := 0
  selectedValid := False
  for (subrow <- 0 until subrows) {
    val earlierHead = (0 until subrows).map { other =>
      val earlierCoordinate = subrowHeadRow(other) < subrowHeadRow(subrow) ||
        (subrowHeadRow(other) === subrowHeadRow(subrow) &&
          fifos.io.pops(other).payload.column <
            fifos.io.pops(subrow).payload.column)
      val sameEarlier = if (other < subrow)
        subrowHeadRow(other) === subrowHeadRow(subrow) &&
          fifos.io.pops(other).payload.column ===
            fifos.io.pops(subrow).payload.column
      else False
      fifos.io.pops(other).valid && (earlierCoordinate || sameEarlier)
    }.reduce(_ || _)
    when(fifos.io.pops(subrow).valid && !earlierHead) {
      selectedValid := True
      selectedRow := subrowHeadRow(subrow)
      selectedColumn := fifos.io.pops(subrow).payload.column
    }
  }
  val selectedSubrows = Vec(Bool(), subrows)
  val everySubrowSafe = (0 until subrows).map { subrow =>
    selectedSubrows(subrow) := fifos.io.pops(subrow).valid &&
      subrowHeadRow(subrow) === selectedRow &&
      fifos.io.pops(subrow).payload.column === selectedColumn
    val lowerBoundSafe = lastIssuedValid(subrow) &&
      (lastIssuedRow(subrow) > selectedRow ||
        (lastIssuedRow(subrow) === selectedRow &&
          lastIssuedColumn(subrow) >= selectedColumn))
    val unopenedHigherRow = !lastIssuedValid(subrow) &&
      subrowActive(subrow) && subrowBaseRow(subrow) > selectedRow
    !subrowActive(subrow) || fifos.io.pops(subrow).valid ||
      subrowClosed(subrow) || lowerBoundSafe || unopenedHigherRow
  }.reduce(_ && _)
  val pendingBElements = acceptedBElements - issuedBElements
  // Use an explicit empty terminal command.  A visible head may share neither
  // row nor column with another visible head, so attaching finish to a partial
  // coordinate batch could close the temporal merge too early.
  val canClose = running && finishSeen &&
    acceptedThisCycle === 0 && !anyFifoValid && pendingBElements === 0
  val terminalQueued = if (cfg.timingCuts) RegInit(False) else False
  val issueFinal = if (cfg.timingCuts) terminalPending else canClose
  val issue = Stream(TrGtIssue(cfg))
  issue.valid := !io.clear && running && !terminalQueued &&
    ((selectedValid && everySubrowSafe) || issueFinal)
  issue.payload.groupId := runningContext
  issue.payload.endOfTile := issueFinal
  for (subrow <- 0 until subrows) {
    val element = issue.payload.heads(subrow)
    val head = fifos.io.pops(subrow).payload
    element.valid := selectedSubrows(subrow) && !issueFinal
    element.aIndex := head.aIndex
    element.k := head.k
    element.column := head.column
    element.value := head.value
  }
  val dispatch = if (cfg.timingCuts) {
    val commandFifo = new StreamFifoLowLatency(TrGtIssue(cfg),
      depth = 2, latency = 1, useVec = false)
    commandFifo.io.flush := io.clear
    commandFifo.io.push << issue
    when(canClose) { terminalPending := True }
    when(issue.fire && issueFinal) { terminalQueued := True }
    when(io.clear || io.start.fire || (engine.io.command.fire && engine.io.command.payload.endOfTile)) {
      terminalPending := False
      terminalQueued := False
    }
    commandFifo.io.pop
  } else issue
  val dispatchContext = dispatch.payload.groupId.asUInt
  val scheduledCommand = PERowCommand(cfg)
  scheduledCommand.mode := TrapezoidDataflow.TrGt
  scheduledCommand.endOfTile := dispatch.payload.endOfTile
  scheduledCommand.responseTag := 0
  scheduledCommand.trip := TrIpPayload(cfg).getZero
  for (subrow <- 0 until subrows;
       offset <- 0 until cfg.macLanesPerSubrow) {
    val index = subrow * cfg.macLanesPerSubrow + offset
    scheduledCommand.gustavson.a(index).valid :=
      aLoaded(dispatchContext)(subrow)(offset) &&
        aStorage(dispatchContext)(subrow)(offset).valid
    scheduledCommand.gustavson.a(index).row :=
      aStorage(dispatchContext)(subrow)(offset).row
    scheduledCommand.gustavson.a(index).k :=
      aStorage(dispatchContext)(subrow)(offset).k
    scheduledCommand.gustavson.a(index).value :=
      aStorage(dispatchContext)(subrow)(offset).value
  }
  for (lane <- 0 until cfg.cacheLineWords) {
    if (lane < subrows) {
      scheduledCommand.gustavson.b(lane) := dispatch.payload.heads(lane)
    } else {
      scheduledCommand.gustavson.b(lane) := GustavsonB(cfg).getZero
    }
  }

  engine.io.command.valid := !io.clear && dispatch.valid
  dispatch.ready := !io.clear && engine.io.command.ready
  engine.io.command.payload := scheduledCommand
  for (subrow <- 0 until subrows) {
    fifos.io.pops(subrow).ready := issue.fire && issue.payload.heads(subrow).valid
    when(fifos.io.pops(subrow).fire) {
      lastIssuedValid(subrow) := True
      lastIssuedRow(subrow) := subrowHeadRow(subrow)
      lastIssuedColumn(subrow) := fifos.io.pops(subrow).payload.column
    }
  }
  val issuedThisCycle = CountOne(issuedBits).resize(32)
  when(issuedThisCycle =/= 0) {
    issuedBElements := issuedBElements + issuedThisCycle
  }
  when(engine.io.command.fire && dispatch.payload.endOfTile) {
    running := False
    finishSeen := False
    aContextPrepared(dispatchContext) := False
  }

  when(io.clear) {
    for (group <- 0 until groupCount;
         subrow <- 0 until subrows;
         offset <- 0 until cfg.macLanesPerSubrow) {
      aLoaded(group)(subrow)(offset) := False
    }
    aContextPrepared.foreach(_ := False)
    runningContext := False
    running := False
    finishSeen := False
    modeError := False
    controlDone := False
    acceptedBElements := 0
    issuedBElements := 0
    lastIssuedValid.foreach(_ := False)
  }
}

object TrGsSpatialState extends SpinalEnum {
  val Idle, Run, Output, AbortDrain = newElement()
}

/** TrGS engine with one accumulator slot per spatial output column. */
class TrGsSpatialEngine(
    tileCfg: GustavsonTileConfig,
    peFactory: TrapezoidConfig => TrapezoidPERowComponent =
      cfg => new TrapezoidPERow(cfg),
    wideOutput: Boolean = false,
    externalPe: Boolean = false,
    externalAccumulatorStorage: Boolean = false
) extends Component {
  private val cfg = tileCfg.core
  private val slots = tileCfg.accumulatorEntries
  private val writebackGroups = slots / cfg.cacheLineWords
  private val writebackGroupIndexWidth = scala.math.max(1, log2Up(writebackGroups))
  private val inFlightWidth = if (cfg.timingCuts) cfg.peOutstandingWidth
    else log2Up(cfg.responseFifoDepth + 5)
  private val responseIndexWidth = scala.math.max(1, log2Up(cfg.outputLanes))
  private val bankIndexWidth = log2Up(cfg.localBanks)
  private val accumulatorWordsPerBank = slots / cfg.localBanks
  private val wordsPerOutputBank = cfg.cacheLineWords / cfg.localBanks
  require((slots & (slots - 1)) == 0,
    "TrGS spatial accumulator entries must be a power of two")
  require(slots >= cfg.macLanes,
    "TrGS needs at least one accumulator slot per spatial MAC lane")
  require(slots % cfg.cacheLineWords == 0,
    "TrGS accumulator slots must divide into complete writeback lines")
  require(cfg.coordinateWidth >= tileCfg.entryIndexWidth)
  require(!externalAccumulatorStorage || cfg.cacheLineWords % cfg.localBanks == 0,
    "external TrGS writeback groups must divide across local-buffer banks")
  require(!externalAccumulatorStorage ||
    wordsPerOutputBank <= cfg.localWordsPerBank,
    "one TrGS writeback group must fit in one local-buffer line per bank")
  require(!externalAccumulatorStorage ||
    accumulatorWordsPerBank <= cfg.localDepthPerBank * cfg.localWordsPerBank,
    "TrGS accumulator must fit in the PE-local SRAM")

  val io = new Bundle {
    val clear = in Bool()
    val command = slave(Stream(TrGsCommand(cfg)))
    val result = master(Stream(MatrixResult(cfg)))
    val resultLine = master(Stream(MatrixResultLine(cfg)))
    val busy = out Bool()
    val done = out Bool()
    val overflow = out Bool()
    val unsupportedMode = out Bool()
    val accumulatorCycles = out UInt(32 bits)
    val accumulatorUpdates = out UInt(32 bits)
    val bankReplayCycles = out UInt(32 bits)
    val debugState = out UInt(3 bits)
    val debugInFlight = out UInt(inFlightWidth bits)
    val debugResponseActive = out Bool()
    val debugPendingResults = out Bits(cfg.outputLanes bits)
    val debugStorageBusy = out Bits(cfg.localBanks bits)
    val debugMergeIssued = out Bits(cfg.localBanks bits)
    val peCommand = if (externalPe) master(Stream(PERowCommand(cfg))) else null
    val peResponse = if (externalPe) slave(Stream(PERowResponse(cfg))) else null
    val peTemporalMrnInputs = if (externalPe)
      Vec(master(Stream(DualModeMrnRequest(cfg))), cfg.localBanks) else null
    val peTemporalMrnOutputs = if (externalPe)
      Vec(slave(Stream(DualModeMrnResponse(cfg))), cfg.localBanks) else null
    val accumulatorStorage = if (externalAccumulatorStorage)
      master(LocalBufferBus(cfg)) else null
  }

  val state = RegInit(TrGsSpatialState.Idle)
  val inputClosed = RegInit(False)
  val doneReg = RegInit(False)
  val overflowReg = RegInit(False)
  val modeErrorReg = RegInit(False)
  val inFlight = Reg(UInt(inFlightWidth bits)) init 0
  val responseActive = RegInit(False)
  val responseReg = Reg(PERowResponse(cfg))
  val pendingResults = Reg(Bits(cfg.outputLanes bits)) init 0
  val outputCursor = Reg(UInt(tileCfg.entryIndexWidth bits)) init 0
  val outputGroupCursor = Reg(UInt(writebackGroupIndexWidth bits)) init 0
  val tileRow = Reg(UInt(cfg.coordinateWidth bits)) init 0
  val tileColumnBase = Reg(UInt(cfg.coordinateWidth bits)) init 0
  val columnBlockValid = RegInit(False)
  val accumulatorCycles = Reg(UInt(32 bits)) init 0
  val accumulatorUpdates = Reg(UInt(32 bits)) init 0
  val bankReplayCycles = Reg(UInt(32 bits)) init 0

  // TrGS is spatial: output columns are distributed over the four local
  // banks, with consecutive words in a bank holding the remaining column
  // index.  The logical slot number is still used at the command boundary so
  // the existing result protocol remains unchanged.
  val slotValid = Array.fill(cfg.localBanks)(
    Vec((0 until accumulatorWordsPerBank).map(_ => RegInit(False))))
  val slotValue = if (externalAccumulatorStorage) null else {
    Array.fill(cfg.localBanks)(
      Vec((0 until accumulatorWordsPerBank).map(_ =>
        Reg(SInt(cfg.accumulatorWidth bits)) init 0)))
  }

  def slotBank(entry: Int): Int = entry % cfg.localBanks
  def slotWord(entry: Int): Int = entry / cfg.localBanks
  def slotValidAt(entry: Int): Bool = slotValid(slotBank(entry))(slotWord(entry))
  def slotValueAt(entry: Int): SInt =
    slotValue(slotBank(entry))(slotWord(entry))

  val slotValidBits = Bits(slots bits)
  for (entry <- 0 until slots) {
    slotValidBits(entry) := slotValidAt(entry)
  }

  io.busy := state =/= TrGsSpatialState.Idle
  io.done := doneReg
  io.overflow := overflowReg
  io.unsupportedMode := modeErrorReg
  io.accumulatorCycles := accumulatorCycles
  io.accumulatorUpdates := accumulatorUpdates
  io.bankReplayCycles := bankReplayCycles
  io.debugState := state.asBits.asUInt.resized
  io.debugInFlight := inFlight
  io.debugResponseActive := responseActive
  io.debugPendingResults := pendingResults

  val adapted = PERowCommand(cfg)
  adapted.mode := io.command.payload.mode
  adapted.endOfTile := io.command.payload.endOfTile
  adapted.responseTag := 0
  adapted.trip := TrIpPayload(cfg).getZero
  for (index <- 0 until cfg.macLanes) {
    if (index == 0) adapted.gustavson.a(index) := io.command.payload.a
    else adapted.gustavson.a(index) := GustavsonA(cfg).getZero
  }
  for (lane <- 0 until cfg.cacheLineWords) {
    adapted.gustavson.b(lane).valid := io.command.payload.b(lane).valid
    adapted.gustavson.b(lane).aIndex := 0
    adapted.gustavson.b(lane).k := io.command.payload.b(lane).k
    adapted.gustavson.b(lane).column := io.command.payload.b(lane).column
    adapted.gustavson.b(lane).value := io.command.payload.b(lane).value
  }

  val supportedMode = io.command.payload.mode === TrapezoidDataflow.TrGs
  val acceptsSupported = (state === TrGsSpatialState.Idle ||
    (state === TrGsSpatialState.Run && !inputClosed)) && supportedMode
  val peCommandReady = Bool()
  val peResponseValid = Bool()
  val peResponsePayload = PERowResponse(cfg)
  val peResponseReady = Bool()
  val temporalMrnInputs = if (externalPe)
    Vec(Stream(DualModeMrnRequest(cfg)), cfg.localBanks) else null
  val temporalMrnOutputs = if (externalPe)
    Vec(Stream(DualModeMrnResponse(cfg)), cfg.localBanks) else null
  val peCommandValid = !io.clear && io.command.valid && acceptsSupported
  if (externalPe) {
    io.peCommand.valid := peCommandValid
    io.peCommand.payload := adapted
    peCommandReady := io.peCommand.ready
    peResponseValid := io.peResponse.valid
    peResponsePayload := io.peResponse.payload
    io.peResponse.ready := peResponseReady
    for (bank <- 0 until cfg.localBanks) {
      io.peTemporalMrnInputs(bank) << temporalMrnInputs(bank)
      temporalMrnOutputs(bank) << io.peTemporalMrnOutputs(bank)
    }
  } else {
    val pe = peFactory(cfg)
    pe.io.command.valid := peCommandValid
    pe.io.command.payload := adapted
    peCommandReady := pe.io.command.ready
    peResponseValid := pe.io.response.valid
    peResponsePayload := pe.io.response.payload
    pe.io.response.ready := peResponseReady
    TrapezoidPERowComponent.tieOffTemporalMrn(pe, cfg)
  }
  io.command.ready := !io.clear && Mux(supportedMode,
    acceptsSupported && peCommandReady,
    state === TrGsSpatialState.Idle)

  val commandFire = io.command.fire && supportedMode
  peResponseReady := !io.clear &&
    (state === TrGsSpatialState.AbortDrain ||
      (state === TrGsSpatialState.Run && !responseActive))
  val responseFire = peResponseValid && peResponseReady
  val commandColumnChoices = Vec(Bool(), cfg.cacheLineWords)
  var earlierCommandColumn: Bool = False
  for (lane <- 0 until cfg.cacheLineWords) {
    commandColumnChoices(lane) := io.command.payload.b(lane).valid &&
      !earlierCommandColumn
    earlierCommandColumn = earlierCommandColumn || io.command.payload.b(lane).valid
  }
  val commandHasColumn = commandColumnChoices.asBits.orR
  val commandFirstColumn = UInt(cfg.coordinateWidth bits)
  commandFirstColumn := 0
  for (lane <- 0 until cfg.cacheLineWords) {
    when(commandColumnChoices(lane)) {
      commandFirstColumn := io.command.payload.b(lane).column
    }
  }
  val commandColumnBase = UInt(cfg.coordinateWidth bits)
  commandColumnBase := commandFirstColumn
  commandColumnBase(tileCfg.entryIndexWidth - 1 downto 0) := 0
  var commandColumnMismatch: Bool = False
  for (lane <- 0 until cfg.cacheLineWords) {
    val laneColumnBase = UInt(cfg.coordinateWidth bits)
    laneColumnBase := io.command.payload.b(lane).column
    laneColumnBase(tileCfg.entryIndexWidth - 1 downto 0) := 0
    commandColumnMismatch = commandColumnMismatch ||
      (io.command.payload.b(lane).valid && laneColumnBase =/= commandColumnBase)
  }

  val updateReadsIssued = Bits(cfg.localBanks bits)
  val completedRmw = Bits(cfg.localBanks bits)
  updateReadsIssued := 0
  completedRmw := 0
  val storageBankBusy = if (externalAccumulatorStorage) {
    Vec((0 until cfg.localBanks).map(_ => RegInit(False)))
  } else null
  val storageUpdateAddress = if (externalAccumulatorStorage) {
    Vec((0 until cfg.localBanks).map(_ =>
      Reg(UInt(cfg.localAddressWidth bits)) init 0))
  } else null
  val storageUpdateWord = if (externalAccumulatorStorage) {
    Vec((0 until cfg.localBanks).map(_ =>
      Reg(UInt(cfg.localWordIndexWidth bits)) init 0))
  } else null
  val storageUpdateValue = if (externalAccumulatorStorage) {
    Vec((0 until cfg.localBanks).map(_ =>
      Reg(SInt(cfg.accumulatorWidth bits)) init 0))
  } else null
  val storageOldValue = if (externalAccumulatorStorage && externalPe) {
    Vec((0 until cfg.localBanks).map(_ =>
      Reg(SInt(cfg.accumulatorWidth bits)) init 0))
  } else null
  val storageOldValid = if (externalAccumulatorStorage && externalPe) {
    Vec((0 until cfg.localBanks).map(_ => RegInit(False)))
  } else null
  val storageMergeIssued = if (externalAccumulatorStorage && externalPe) {
    Vec((0 until cfg.localBanks).map(_ => RegInit(False)))
  } else null
  io.debugStorageBusy := (if (externalAccumulatorStorage)
    storageBankBusy.asBits else B(0, cfg.localBanks bits))
  io.debugMergeIssued := (if (externalAccumulatorStorage && externalPe)
    storageMergeIssued.asBits else B(0, cfg.localBanks bits))
  val storageUpdateRow = if (externalAccumulatorStorage && externalPe) {
    Vec((0 until cfg.localBanks).map(_ =>
      Reg(UInt(cfg.coordinateWidth bits)) init 0))
  } else null
  val storageUpdateColumn = if (externalAccumulatorStorage && externalPe) {
    Vec((0 until cfg.localBanks).map(_ =>
      Reg(UInt(cfg.coordinateWidth bits)) init 0))
  } else null
  val outputFetchPending = if (externalAccumulatorStorage) RegInit(False) else null
  val outputLineLoaded = if (externalAccumulatorStorage) RegInit(False) else null
  val outputLoadedGroup = if (externalAccumulatorStorage) {
    Reg(UInt(writebackGroupIndexWidth bits)) init 0
  } else null
  val outputLineData = if (externalAccumulatorStorage) {
    Vec((0 until cfg.localBanks).map(_ =>
      Reg(Bits(cfg.localLineWidth bits)) init 0))
  } else null

  if (externalAccumulatorStorage) {
    for (bank <- 0 until cfg.localBanks) {
      io.accumulatorStorage.writes(bank).valid := False
      io.accumulatorStorage.writes(bank).payload.address := 0
      io.accumulatorStorage.writes(bank).payload.data := 0
      io.accumulatorStorage.writes(bank).payload.mask := 0
      io.accumulatorStorage.readCommands(bank).valid := False
      io.accumulatorStorage.readCommands(bank).payload := 0

      val oldValue = SInt(cfg.accumulatorWidth bits)
      oldValue := 0
      for (word <- 0 until cfg.localWordsPerBank) {
        when(storageUpdateWord(bank) === word) {
          val high = (word + 1) * cfg.accumulatorWidth - 1
          val low = word * cfg.accumulatorWidth
          oldValue := io.accumulatorStorage.readResponses(bank).payload(
            high downto low).asSInt
        }
      }
      val updateData = Bits(cfg.localLineWidth bits)
      val updateMask = Bits(cfg.localLineBytes bits)
      updateData := 0
      updateMask := 0
      for (word <- 0 until cfg.localWordsPerBank) {
        when(storageUpdateWord(bank) === word) {
          val maskHigh = (word + 1) * (cfg.accumulatorWidth / 8) - 1
          val maskLow = word * (cfg.accumulatorWidth / 8)
          updateMask(maskHigh downto maskLow).setAll()
        }
      }
      if (externalPe) {
        val oldAvailable = storageOldValid(bank) ||
          io.accumulatorStorage.readResponses(bank).valid
        temporalMrnInputs(bank).valid := storageBankBusy(bank) && oldAvailable &&
          !storageMergeIssued(bank)
        temporalMrnInputs(bank).payload.mode := MrnNodeMode.GustavsonMerge
        temporalMrnInputs(bank).payload.left.valid := True
        temporalMrnInputs(bank).payload.left.row := storageUpdateRow(bank)
        temporalMrnInputs(bank).payload.left.column := storageUpdateColumn(bank)
        temporalMrnInputs(bank).payload.left.value :=
          Mux(storageOldValid(bank), storageOldValue(bank), oldValue)
        temporalMrnInputs(bank).payload.right.valid := True
        temporalMrnInputs(bank).payload.right.row := storageUpdateRow(bank)
        temporalMrnInputs(bank).payload.right.column := storageUpdateColumn(bank)
        temporalMrnInputs(bank).payload.right.value := storageUpdateValue(bank)
        temporalMrnOutputs(bank).ready := True

        when(temporalMrnInputs(bank).fire) {
          storageMergeIssued(bank) := True
        }

        when(io.accumulatorStorage.readResponses(bank).valid &&
            !temporalMrnOutputs(bank).fire) {
          storageOldValue(bank) := oldValue
          storageOldValid(bank) := True
        }
        when(temporalMrnOutputs(bank).fire) {
          io.accumulatorStorage.writes(bank).valid := True
          io.accumulatorStorage.writes(bank).payload.address :=
            storageUpdateAddress(bank)
          val writeData = Bits(cfg.localLineWidth bits)
          writeData := updateData
          for (word <- 0 until cfg.localWordsPerBank) {
            when(storageUpdateWord(bank) === word) {
              val dataHigh = (word + 1) * cfg.accumulatorWidth - 1
              val dataLow = word * cfg.accumulatorWidth
              writeData(dataHigh downto dataLow) :=
                temporalMrnOutputs(bank).payload.first.value.asBits
            }
          }
          io.accumulatorStorage.writes(bank).payload.data := writeData
          io.accumulatorStorage.writes(bank).payload.mask := updateMask
          storageBankBusy(bank) := False
          storageOldValid(bank) := False
          storageMergeIssued(bank) := False
          completedRmw(bank) := True
        }
      } else {
        val updatedValue = (oldValue + storageUpdateValue(bank)).resized
        when(storageBankBusy(bank) &&
            io.accumulatorStorage.readResponses(bank).valid) {
          io.accumulatorStorage.writes(bank).valid := True
          io.accumulatorStorage.writes(bank).payload.address :=
            storageUpdateAddress(bank)
          val writeData = Bits(cfg.localLineWidth bits)
          writeData := updateData
          for (word <- 0 until cfg.localWordsPerBank) {
            when(storageUpdateWord(bank) === word) {
              val dataHigh = (word + 1) * cfg.accumulatorWidth - 1
              val dataLow = word * cfg.accumulatorWidth
              writeData(dataHigh downto dataLow) := updatedValue.asBits
            }
          }
          io.accumulatorStorage.writes(bank).payload.data := writeData
          io.accumulatorStorage.writes(bank).payload.mask := updateMask
          storageBankBusy(bank) := False
          completedRmw(bank) := True
        }
      }
    }
  }

  val bankStageValid = if (cfg.timingCuts)
    Vec((0 until cfg.localBanks).map(_ => RegInit(False))) else null
  val bankStageBusy = if (cfg.timingCuts) bankStageValid.asBits.orR else False
  val bankGrants = Vec(Bits(cfg.outputLanes bits), cfg.localBanks)
  for (bank <- 0 until cfg.localBanks) {
    val canStage = if (cfg.timingCuts && externalAccumulatorStorage)
      !bankStageValid(bank) || !storageBankBusy(bank) else True
    var earlierMatch: Bool = False
    for (lane <- 0 until cfg.outputLanes) {
      val result = responseReg.results(lane)
      val resultSlot = result.column(tileCfg.entryIndexWidth - 1 downto 0)
      val resultWordInBank = (resultSlot >> bankIndexWidth)
        .resize(tileCfg.entryIndexWidth)
      val resultLineAddress = (resultWordInBank >> cfg.localWordIndexWidth)
        .resize(cfg.localAddressWidth)
      val resultWordOffset = resultWordInBank.resize(cfg.localWordIndexWidth)
      val samePendingSlot = if (!cfg.timingCuts && externalAccumulatorStorage && !externalPe) {
        storageBankBusy(bank) &&
          resultLineAddress === storageUpdateAddress(bank) &&
          resultWordOffset === storageUpdateWord(bank)
      } else False
      val bankMatches = pendingResults(lane) && result.valid &&
        result.column(bankIndexWidth - 1 downto 0) === bank &&
        (if (cfg.timingCuts) canStage && !io.clear
        else if (externalAccumulatorStorage)
          !storageBankBusy(bank) || samePendingSlot else True)
      bankGrants(bank)(lane) := bankMatches && !earlierMatch
      earlierMatch = earlierMatch || bankMatches
    }
  }

  val issuedResults = Bits(cfg.outputLanes bits)
  for (lane <- 0 until cfg.outputLanes) {
    issuedResults(lane) := (0 until cfg.localBanks)
      .map(bank => bankGrants(bank)(lane)).reduce(_ || _)
  }
  val remainingResults = pendingResults & ~issuedResults
  val capturedResults = Bits(cfg.outputLanes bits)
  for (lane <- 0 until cfg.outputLanes) {
    capturedResults(lane) := peResponsePayload.results(lane).valid
  }
  val storageUpdatesBusy = if (externalAccumulatorStorage) {
    storageBankBusy.asBits.orR
  } else False
  val responseDrained = if (cfg.timingCuts)
    responseActive && !pendingResults.orR && !bankStageBusy && !storageUpdatesBusy
  else responseActive && (!pendingResults.orR || !remainingResults.orR) &&
    !storageUpdatesBusy && !updateReadsIssued.orR
  val grantedNewEntry = Bits(cfg.localBanks bits)
  val grantedUpdates = Bits(cfg.localBanks bits)
  grantedNewEntry := 0
  grantedUpdates := 0

  for (bank <- 0 until cfg.localBanks) {
    val grantLane = UInt(responseIndexWidth bits)
    grantLane := 0
    for (lane <- 0 until cfg.outputLanes) {
      when(bankGrants(bank)(lane)) { grantLane := lane }
    }
    val hasGrant = bankGrants(bank).orR
    val (grantFound, result) = if (cfg.timingCuts) {
      val staged = Reg(MatrixResult(cfg))
      val consume = bankStageValid(bank) && !io.clear &&
        (if (externalAccumulatorStorage) !storageBankBusy(bank) else True)
      when(consume || io.clear) { bankStageValid(bank) := False }
      when(hasGrant) {
        staged := responseReg.results(grantLane)
        bankStageValid(bank) := True
      }
      (consume, staged)
    } else (hasGrant, responseReg.results(grantLane))
    val slot = result.column(tileCfg.entryIndexWidth - 1 downto 0)
    val wordInBank = (slot >> bankIndexWidth)
      .resize(tileCfg.entryIndexWidth)
    val lineAddress = (wordInBank >> cfg.localWordIndexWidth)
      .resize(cfg.localAddressWidth)
    val wordOffset = wordInBank.resize(cfg.localWordIndexWidth)
    val expectedColumn = UInt(cfg.coordinateWidth bits)
    expectedColumn := tileColumnBase | slot.resize(cfg.coordinateWidth)
    val coordinateCollision = tileRow =/= result.row ||
      expectedColumn =/= result.column
    val selectedSlotValid = Bool()
    if (cfg.timingCuts) {
      selectedSlotValid := slotValid(bank)(wordInBank.resized)
    } else {
      selectedSlotValid := False
      for (entry <- 0 until slots) {
        when(slot === entry) { selectedSlotValid := slotValidAt(entry) }
      }
    }
    grantedNewEntry(bank) := responseActive && grantFound &&
      !coordinateCollision && !selectedSlotValid
    grantedUpdates(bank) := responseActive && grantFound &&
      !coordinateCollision && !responseReg.overflow &&
      (if (externalAccumulatorStorage) {
        if (externalPe) !selectedSlotValid else {
          !selectedSlotValid || storageBankBusy(bank) &&
            lineAddress === storageUpdateAddress(bank) &&
            wordOffset === storageUpdateWord(bank)
        }
      } else True)

    when(responseActive && grantFound && !responseReg.overflow) {
      when(coordinateCollision) {
        overflowReg := True
      } otherwise {
        if (externalAccumulatorStorage) {
          when(selectedSlotValid) {
            val samePendingSlot = if (externalPe) False else {
              storageBankBusy(bank) &&
                lineAddress === storageUpdateAddress(bank) &&
                wordOffset === storageUpdateWord(bank)
            }
            when(samePendingSlot) {
              storageUpdateValue(bank) :=
                (storageUpdateValue(bank) + result.value).resized
            } otherwise {
              io.accumulatorStorage.readCommands(bank).valid := True
              io.accumulatorStorage.readCommands(bank).payload := lineAddress
              storageUpdateAddress(bank) := lineAddress
              storageUpdateWord(bank) := wordOffset
              storageUpdateValue(bank) := result.value
              storageBankBusy(bank) := True
              updateReadsIssued(bank) := True
              if (externalPe) {
                storageUpdateRow(bank) := result.row
                storageUpdateColumn(bank) := result.column
                storageOldValid(bank) := False
                storageMergeIssued(bank) := False
              }
            }
          } otherwise {
            val directData = Bits(cfg.localLineWidth bits)
            val directMask = Bits(cfg.localLineBytes bits)
            directData := 0
            directMask := 0
            for (word <- 0 until cfg.localWordsPerBank) {
              when(wordOffset === word) {
                val dataHigh = (word + 1) * cfg.accumulatorWidth - 1
                val dataLow = word * cfg.accumulatorWidth
                val maskHigh =
                  (word + 1) * (cfg.accumulatorWidth / 8) - 1
                val maskLow = word * (cfg.accumulatorWidth / 8)
                directData(dataHigh downto dataLow) := result.value.asBits
                directMask(maskHigh downto maskLow).setAll()
              }
            }
            io.accumulatorStorage.writes(bank).valid := True
            io.accumulatorStorage.writes(bank).payload.address := lineAddress
            io.accumulatorStorage.writes(bank).payload.data := directData
            io.accumulatorStorage.writes(bank).payload.mask := directMask
            if (cfg.timingCuts) {
              slotValid(bank)(wordInBank.resized) := True
            } else {
              for (entry <- 0 until slots) {
                when(slot === entry) { slotValidAt(entry) := True }
              }
            }
          }
        } else {
          for (entry <- 0 until slots) {
            when(slot === entry) {
              when(slotValidAt(entry)) {
                slotValueAt(entry) :=
                  (slotValueAt(entry) + result.value).resized
              } otherwise {
                slotValidAt(entry) := True
                slotValueAt(entry) := result.value
              }
            }
          }
        }
      }
    }
  }
  val outputChoices = Vec(Bool(), slots)
  var earlierOutput: Bool = False
  for (entry <- 0 until slots) {
    val eligible = slotValidAt(entry) &&
      U(entry, tileCfg.entryIndexWidth bits) >= outputCursor
    outputChoices(entry) := eligible && !earlierOutput
    earlierOutput = earlierOutput || eligible
  }
  val outputFound = outputChoices.asBits.orR
  val outputSlot = UInt(tileCfg.entryIndexWidth bits)
  outputSlot := 0
  for (entry <- 0 until slots) {
    when(outputChoices(entry)) { outputSlot := entry }
  }
  val laterOutput = Vec(Bool(), slots)
  for (entry <- 0 until slots) {
    laterOutput(entry) := slotValidAt(entry) &&
      U(entry, tileCfg.entryIndexWidth bits) > outputSlot
  }

  val selectedOutputValue = SInt(cfg.accumulatorWidth bits)
  selectedOutputValue := 0
  for (entry <- 0 until slots) {
    when(outputSlot === entry) {
      if (externalAccumulatorStorage) {
        val bank = slotBank(entry)
        val word = slotWord(entry) % cfg.localWordsPerBank
        val high = (word + 1) * cfg.accumulatorWidth - 1
        val low = word * cfg.accumulatorWidth
        selectedOutputValue := outputLineData(bank)(high downto low).asSInt
      } else {
        selectedOutputValue := slotValueAt(entry)
      }
    }
  }

  io.result.payload.valid := True
  io.result.payload.row := tileRow
  io.result.payload.column := tileColumnBase |
    outputSlot.resize(cfg.coordinateWidth)
  io.result.payload.value := selectedOutputValue
  io.result.payload.endOfTile := !laterOutput.asBits.orR

  val lineGroupValid = Vec(Bool(), writebackGroups)
  for (group <- 0 until writebackGroups) {
    lineGroupValid(group) := (0 until cfg.cacheLineWords)
      .map(lane => slotValidAt(group * cfg.cacheLineWords + lane))
      .reduce(_ || _)
  }
  val lineGroupChoices = Vec(Bool(), writebackGroups)
  var earlierLineGroup: Bool = False
  for (group <- 0 until writebackGroups) {
    val eligible = lineGroupValid(group) &&
      U(group, writebackGroupIndexWidth bits) >= outputGroupCursor
    lineGroupChoices(group) := eligible && !earlierLineGroup
    earlierLineGroup = earlierLineGroup || eligible
  }
  val lineFound = lineGroupChoices.asBits.orR
  val lineGroup = UInt(writebackGroupIndexWidth bits)
  lineGroup := 0
  for (group <- 0 until writebackGroups) {
    when(lineGroupChoices(group)) { lineGroup := group }
  }
  val laterLineGroups = Vec(Bool(), writebackGroups)
  for (group <- 0 until writebackGroups) {
    laterLineGroups(group) := lineGroupValid(group) &&
      U(group, writebackGroupIndexWidth bits) > lineGroup
  }
  val lineIsFinal = !laterLineGroups.asBits.orR
  val outputSlotGroup = (outputSlot / cfg.cacheLineWords)
    .resize(writebackGroupIndexWidth)
  val laterInOutputGroup = Vec(Bool(), slots)
  for (entry <- 0 until slots) {
    laterInOutputGroup(entry) := slotValidAt(entry) &&
      U(entry, tileCfg.entryIndexWidth bits) > outputSlot &&
      U(entry / cfg.cacheLineWords, writebackGroupIndexWidth bits) ===
        outputSlotGroup
  }
  val desiredOutputGroup = UInt(writebackGroupIndexWidth bits)
  val desiredOutputFound = Bool()
  if (wideOutput) {
    desiredOutputGroup := lineGroup
    desiredOutputFound := lineFound
  } else {
    desiredOutputGroup := outputSlotGroup
    desiredOutputFound := outputFound
  }
  val loadedOutputGroup = if (externalAccumulatorStorage) {
    outputLineLoaded && outputLoadedGroup === desiredOutputGroup
  } else True

  if (externalAccumulatorStorage) {
    val groupWordBase = (desiredOutputGroup.resize(
      writebackGroupIndexWidth + log2Up(wordsPerOutputBank + 1)) *
      wordsPerOutputBank).resized
    val fetchAddress = (groupWordBase >> cfg.localWordIndexWidth)
      .resize(cfg.localAddressWidth)
    when(state === TrGsSpatialState.Output && desiredOutputFound &&
        !outputLineLoaded && !outputFetchPending) {
      for (bank <- 0 until cfg.localBanks) {
        io.accumulatorStorage.readCommands(bank).valid := True
        io.accumulatorStorage.readCommands(bank).payload := fetchAddress
      }
      outputLoadedGroup := desiredOutputGroup
      outputFetchPending := True
    }
    val allOutputBanksValid = io.accumulatorStorage.readResponses
      .map(_.valid).reduce(_ && _)
    when(outputFetchPending && allOutputBanksValid) {
      for (bank <- 0 until cfg.localBanks) {
        outputLineData(bank) :=
          io.accumulatorStorage.readResponses(bank).payload
      }
      outputFetchPending := False
      outputLineLoaded := True
    }
  }

  val lineValids = Bits(cfg.cacheLineWords bits)
  io.resultLine.payload.endOfTile := lineIsFinal
  for (lane <- 0 until cfg.cacheLineWords) {
    io.resultLine.payload.results(lane).valid := False
    io.resultLine.payload.results(lane).row := 0
    io.resultLine.payload.results(lane).column := 0
    io.resultLine.payload.results(lane).value := 0
    lineValids(lane) := False
    for (group <- 0 until writebackGroups) {
      val entry = group * cfg.cacheLineWords + lane
      when(lineGroup === group) {
        lineValids(lane) := slotValidAt(entry)
        io.resultLine.payload.results(lane).valid := slotValidAt(entry)
        io.resultLine.payload.results(lane).row := tileRow
        io.resultLine.payload.results(lane).column := tileColumnBase |
          U(entry, cfg.coordinateWidth bits)
        if (externalAccumulatorStorage) {
          val bank = slotBank(entry)
          val word = slotWord(entry) % cfg.localWordsPerBank
          val high = (word + 1) * cfg.accumulatorWidth - 1
          val low = word * cfg.accumulatorWidth
          io.resultLine.payload.results(lane).value :=
            outputLineData(bank)(high downto low).asSInt
        } else {
          io.resultLine.payload.results(lane).value := slotValueAt(entry)
        }
      }
    }
  }
  io.resultLine.payload.count := CountOne(lineValids).resized
  for (lane <- 0 until cfg.cacheLineWords) {
    val laterInLine = if (lane == cfg.cacheLineWords - 1) False
      else lineValids(cfg.cacheLineWords - 1 downto lane + 1).orR
    io.resultLine.payload.results(lane).endOfTile :=
      lineIsFinal && lineValids(lane) && !laterInLine
  }

  if (wideOutput) {
    io.result.valid := False
    io.resultLine.valid := state === TrGsSpatialState.Output && lineFound &&
      loadedOutputGroup
  } else {
    io.result.valid := state === TrGsSpatialState.Output && outputFound &&
      loadedOutputGroup
    io.resultLine.valid := False
  }

  when(commandFire =/= responseFire) {
    when(commandFire) { inFlight := inFlight + 1 }
      .otherwise { inFlight := inFlight - 1 }
  }
  when(responseFire && state === TrGsSpatialState.Run) {
    responseReg := peResponsePayload
    pendingResults := capturedResults
    responseActive := True
  } elsewhen (responseActive) {
    pendingResults := remainingResults
    when(responseDrained) {
      responseActive := False
      pendingResults := 0
    }
  }
  when(responseActive && (pendingResults.orR || bankStageBusy || storageUpdatesBusy)) {
    accumulatorCycles := accumulatorCycles + 1
    accumulatorUpdates := accumulatorUpdates +
      CountOne(grantedUpdates).resize(32) + CountOne(completedRmw).resize(32)
    when(remainingResults.orR) {
      bankReplayCycles := bankReplayCycles + 1
    }
  }

  switch(state) {
    is(TrGsSpatialState.Idle) {
      when(io.command.fire) {
        doneReg := False
        when(supportedMode) {
          for (entry <- 0 until slots) slotValidAt(entry) := False
          tileRow := io.command.payload.a.row
          tileColumnBase := commandColumnBase
          columnBlockValid := commandHasColumn
          overflowReg := commandColumnMismatch
          modeErrorReg := False
          accumulatorCycles := 0
          accumulatorUpdates := 0
          bankReplayCycles := 0
          inputClosed := io.command.payload.endOfTile
          state := TrGsSpatialState.Run
        } otherwise {
          modeErrorReg := True
          doneReg := True
        }
      }
    }

    is(TrGsSpatialState.Run) {
      when(commandFire) {
        when(io.command.payload.a.row =/= tileRow || commandColumnMismatch ||
            (columnBlockValid && commandHasColumn &&
              commandColumnBase =/= tileColumnBase)) {
          overflowReg := True
        }
        when(!columnBlockValid && commandHasColumn) {
          tileColumnBase := commandColumnBase
          columnBlockValid := True
        }
      }
      when(commandFire && io.command.payload.endOfTile) {
        inputClosed := True
      }
      when(responseActive && responseReg.overflow) {
        overflowReg := True
      }
      when(responseDrained) {
        when(responseReg.results(0).endOfTile) {
          inputClosed := False
          when(slotValidBits.orR ||
              grantedNewEntry.orR) {
            outputCursor := 0
            outputGroupCursor := 0
            if (externalAccumulatorStorage) {
              outputFetchPending := False
              outputLineLoaded := False
            }
            state := TrGsSpatialState.Output
          } otherwise {
            doneReg := True
            state := TrGsSpatialState.Idle
          }
        }
      }
    }

    is(TrGsSpatialState.Output) {
      if (wideOutput) {
        when(io.resultLine.fire) {
          if (externalAccumulatorStorage) outputLineLoaded := False
          when(io.resultLine.payload.endOfTile) {
            for (entry <- 0 until slots) slotValidAt(entry) := False
            doneReg := True
            state := TrGsSpatialState.Idle
          } otherwise {
            outputGroupCursor := lineGroup + 1
          }
        }
      } else {
        when(io.result.fire) {
          if (externalAccumulatorStorage) {
            when(!laterInOutputGroup.asBits.orR) {
              outputLineLoaded := False
            }
          }
          when(io.result.payload.endOfTile) {
            for (entry <- 0 until slots) slotValidAt(entry) := False
            doneReg := True
            state := TrGsSpatialState.Idle
          } otherwise {
            outputCursor := outputSlot + 1
          }
        }
      }
    }

    is(TrGsSpatialState.AbortDrain) {
      when(responseFire && inFlight === 1) {
        inFlight := 0
        state := TrGsSpatialState.Idle
      }
    }
  }

  when(io.clear) {
    for (entry <- 0 until slots) slotValidAt(entry) := False
    columnBlockValid := False
    inputClosed := False
    doneReg := False
    overflowReg := False
    modeErrorReg := False
    accumulatorCycles := 0
    accumulatorUpdates := 0
    bankReplayCycles := 0
    responseActive := False
    pendingResults := 0
    if (externalAccumulatorStorage) {
      for (bank <- 0 until cfg.localBanks) storageBankBusy(bank) := False
      if (externalPe) {
        for (bank <- 0 until cfg.localBanks) {
          storageOldValid(bank) := False
          storageMergeIssued(bank) := False
        }
      }
      outputFetchPending := False
      outputLineLoaded := False
    }
    when(inFlight === 0) { state := TrGsSpatialState.Idle }
      .otherwise { state := TrGsSpatialState.AbortDrain }
  }
}

/** One spatial TrGS accumulator per physical PE row. */
class TrGsSpatialArray(
    tileCfg: GustavsonTileConfig,
    peFactory: TrapezoidConfig => TrapezoidPERowComponent =
      cfg => new TrapezoidPERow(cfg),
    wideOutput: Boolean = false
) extends Component {
  private val cfg = tileCfg.core

  val io = new Bundle {
    val clear = in Bool()
    val commands = Vec(slave(Stream(TrGsCommand(cfg))), cfg.peRows)
    val results = Vec(master(Stream(MatrixResult(cfg))), cfg.peRows)
    val resultLines = Vec(master(Stream(MatrixResultLine(cfg))), cfg.peRows)
    val busy = out Bits(cfg.peRows bits)
    val done = out Bits(cfg.peRows bits)
    val overflow = out Bits(cfg.peRows bits)
    val unsupportedMode = out Bits(cfg.peRows bits)
    val accumulatorCycles = out Vec(UInt(32 bits), cfg.peRows)
    val accumulatorUpdates = out Vec(UInt(32 bits), cfg.peRows)
    val bankReplayCycles = out Vec(UInt(32 bits), cfg.peRows)
  }

  val engines = Array.fill(cfg.peRows)(
    new TrGsSpatialEngine(tileCfg, peFactory, wideOutput))
  for (row <- 0 until cfg.peRows) {
    engines(row).io.clear := io.clear
    engines(row).io.command <> io.commands(row)
    engines(row).io.result <> io.results(row)
    engines(row).io.resultLine <> io.resultLines(row)
    io.busy(row) := engines(row).io.busy
    io.done(row) := engines(row).io.done
    io.overflow(row) := engines(row).io.overflow
    io.unsupportedMode(row) := engines(row).io.unsupportedMode
    io.accumulatorCycles(row) := engines(row).io.accumulatorCycles
    io.accumulatorUpdates(row) := engines(row).io.accumulatorUpdates
    io.bankReplayCycles(row) := engines(row).io.bankReplayCycles
  }
}

/** Shared narrow TrGS command/result boundary for all spatial PE rows.
  *
  * Commands up to one `endOfTile` marker remain on the same row.  A closed
  * tile can drain through the result port while a new tile starts on another
  * free row.  Arbitration is locked until the selected tile's final result.
  */
class TrGsSpatialRowScheduler(
    tileCfg: GustavsonTileConfig,
    peFactory: TrapezoidConfig => TrapezoidPERowComponent =
      cfg => new TrapezoidPERow(cfg),
    wideOutput: Boolean = false,
    externalArray: Boolean = false
) extends Component {
  private val cfg = tileCfg.core
  private val rowIndexWidth = scala.math.max(1, log2Up(cfg.peRows))

  val io = new Bundle {
    val clear = in Bool()
    val command = slave(Stream(TrGsCommand(cfg)))
    val result = master(Stream(MatrixResult(cfg)))
    val resultLine = master(Stream(MatrixResultLine(cfg)))
    val allocated = out Bits(cfg.peRows bits)
    val busy = out Bits(cfg.peRows bits)
    val overflow = out Bits(cfg.peRows bits)
    val unsupportedMode = out Bits(cfg.peRows bits)
    val assignedTiles = out UInt(32 bits)
    val completedTiles = out UInt(32 bits)
    val rowCommands = if (externalArray)
      Vec(master(Stream(TrGsCommand(cfg))), cfg.peRows) else null
    val rowResults = if (externalArray)
      Vec(slave(Stream(MatrixResult(cfg))), cfg.peRows) else null
    val rowResultLines = if (externalArray)
      Vec(slave(Stream(MatrixResultLine(cfg))), cfg.peRows) else null
    val rowBusy = if (externalArray) in Bits(cfg.peRows bits) else null
    val rowDone = if (externalArray) in Bits(cfg.peRows bits) else null
    val rowOverflow = if (externalArray) in Bits(cfg.peRows bits) else null
    val rowUnsupportedMode = if (externalArray)
      in Bits(cfg.peRows bits) else null
  }

  val array = if (externalArray) null
    else new TrGsSpatialArray(tileCfg, peFactory, wideOutput)
  val rowCommands = Vec(Stream(TrGsCommand(cfg)), cfg.peRows)
  val rowResults = Vec(Stream(MatrixResult(cfg)), cfg.peRows)
  val rowResultLines = Vec(Stream(MatrixResultLine(cfg)), cfg.peRows)
  val rowBusy = Bits(cfg.peRows bits)
  val rowDone = Bits(cfg.peRows bits)
  val rowOverflow = Bits(cfg.peRows bits)
  val rowUnsupportedMode = Bits(cfg.peRows bits)
  if (externalArray) {
    for (row <- 0 until cfg.peRows) {
      io.rowCommands(row) << rowCommands(row)
      rowResults(row) << io.rowResults(row)
      rowResultLines(row) << io.rowResultLines(row)
    }
    rowBusy := io.rowBusy
    rowDone := io.rowDone
    rowOverflow := io.rowOverflow
    rowUnsupportedMode := io.rowUnsupportedMode
  } else {
    array.io.clear := io.clear
    for (row <- 0 until cfg.peRows) {
      array.io.commands(row) << rowCommands(row)
      rowResults(row) << array.io.results(row)
      rowResultLines(row) << array.io.resultLines(row)
    }
    rowBusy := array.io.busy
    rowDone := array.io.done
    rowOverflow := array.io.overflow
    rowUnsupportedMode := array.io.unsupportedMode
  }
  io.busy := rowBusy
  io.overflow := rowOverflow
  io.unsupportedMode := rowUnsupportedMode

  val allocated = Vec((0 until cfg.peRows).map(_ => RegInit(False)))
  val closing = Vec((0 until cfg.peRows).map(_ => RegInit(False)))
  val inputActive = RegInit(False)
  val inputRow = Reg(UInt(rowIndexWidth bits)) init 0
  val assignedTiles = Reg(UInt(32 bits)) init 0
  val completedTiles = Reg(UInt(32 bits)) init 0
  io.allocated := allocated.asBits
  io.assignedTiles := assignedTiles
  io.completedTiles := completedTiles

  val freeChoices = Vec(Bool(), cfg.peRows)
  var earlierFree: Bool = False
  for (row <- 0 until cfg.peRows) {
    freeChoices(row) := !allocated(row) && !earlierFree
    earlierFree = earlierFree || !allocated(row)
  }
  val freeFound = freeChoices.asBits.orR
  val freeRow = UInt(rowIndexWidth bits)
  freeRow := 0
  for (row <- 0 until cfg.peRows) {
    when(freeChoices(row)) { freeRow := row }
  }

  val selectedInputRow = UInt(rowIndexWidth bits)
  selectedInputRow := Mux(inputActive, inputRow, freeRow)
  val inputRouteValid = inputActive || freeFound
  io.command.ready := False
  for (row <- 0 until cfg.peRows) {
    rowCommands(row).valid := io.command.valid && inputRouteValid &&
      selectedInputRow === row
    rowCommands(row).payload := io.command.payload
    when(inputRouteValid && selectedInputRow === row) {
      io.command.ready := rowCommands(row).ready
    }
  }

  val supportedInputMode = io.command.payload.mode === TrapezoidDataflow.TrGs
  when(io.command.fire) {
    when(!inputActive) {
      for (row <- 0 until cfg.peRows) {
        when(selectedInputRow === row) { allocated(row) := True }
      }
      assignedTiles := assignedTiles + 1
    }
    when(io.command.payload.endOfTile || !supportedInputMode) {
      inputActive := False
      for (row <- 0 until cfg.peRows) {
        when(selectedInputRow === row) { closing(row) := True }
      }
    } otherwise {
      inputActive := True
      inputRow := selectedInputRow
    }
  }

  val completionBits = Bits(cfg.peRows bits)
  for (row <- 0 until cfg.peRows) {
    completionBits(row) := allocated(row) && closing(row) && rowDone(row)
    when(completionBits(row)) {
      allocated(row) := False
      closing(row) := False
    }
  }
  val completionsThisCycle = CountOne(completionBits).resize(32)
  when(completionsThisCycle =/= 0) {
    completedTiles := completedTiles + completionsThisCycle
  }

  val outputChoices = Vec(Bool(), cfg.peRows)
  var earlierOutput: Bool = False
  for (row <- 0 until cfg.peRows) {
    val rowValid = if (wideOutput) rowResultLines(row).valid
      else rowResults(row).valid
    outputChoices(row) := rowValid && !earlierOutput
    earlierOutput = earlierOutput || rowValid
  }
  val outputFound = outputChoices.asBits.orR
  val chosenOutputRow = UInt(rowIndexWidth bits)
  chosenOutputRow := 0
  for (row <- 0 until cfg.peRows) {
    when(outputChoices(row)) { chosenOutputRow := row }
  }

  val outputLocked = RegInit(False)
  val outputRow = Reg(UInt(rowIndexWidth bits)) init 0
  val selectedOutputRow = UInt(rowIndexWidth bits)
  selectedOutputRow := Mux(outputLocked, outputRow, chosenOutputRow)
  val outputRouteValid = !io.clear && (outputLocked || outputFound)
  io.result.valid := False
  io.result.payload := MatrixResult(cfg).getZero
  io.resultLine.valid := False
  io.resultLine.payload := MatrixResultLine(cfg).getZero
  for (row <- 0 until cfg.peRows) {
    if (wideOutput) {
      rowResults(row).ready := False
      rowResultLines(row).ready := io.resultLine.ready &&
        outputRouteValid && selectedOutputRow === row
      when(outputRouteValid && selectedOutputRow === row) {
        io.resultLine.valid := rowResultLines(row).valid
        io.resultLine.payload := rowResultLines(row).payload
      }
    } else {
      rowResultLines(row).ready := False
      rowResults(row).ready := io.result.ready && outputRouteValid &&
        selectedOutputRow === row
      when(outputRouteValid && selectedOutputRow === row) {
        io.result.valid := rowResults(row).valid
        io.result.payload := rowResults(row).payload
      }
    }
  }

  when(!outputLocked && outputFound) {
    outputLocked := True
    outputRow := chosenOutputRow
  }
  if (wideOutput) {
    when(io.resultLine.fire && io.resultLine.payload.endOfTile) {
      outputLocked := False
    }
  } else {
    when(io.result.fire && io.result.payload.endOfTile) {
      outputLocked := False
    }
  }

  when(io.clear) {
    for (row <- 0 until cfg.peRows) {
      allocated(row) := False
      closing(row) := False
    }
    inputActive := False
    outputLocked := False
    assignedTiles := 0
    completedTiles := 0
  }
}

object GenerateTrGtSubrowScheduler extends App {
  SpinalConfig(
    mode = Verilog,
    targetDirectory = "generated-trgt",
    oneFilePerComponent = true
  ).generate(new TrGtSubrowScheduler(GustavsonTileConfig(TrapezoidConfig.small)))
}

object GenerateTrGsSpatialEngine extends App {
  SpinalConfig(
    mode = Verilog,
    targetDirectory = "generated-trgs",
    oneFilePerComponent = true
  ).generate(new TrGsSpatialEngine(GustavsonTileConfig(TrapezoidConfig.small)))
}

object GenerateTrGsSpatialRowScheduler extends App {
  SpinalConfig(
    mode = Verilog,
    targetDirectory = "generated-trgs-scheduler",
    oneFilePerComponent = true
  ).generate(new TrGsSpatialRowScheduler(
    GustavsonTileConfig(TrapezoidConfig.small)))
}

object GeneratePaperTrGsSpatialEngine extends App {
  SpinalConfig(
    mode = Verilog,
    targetDirectory = "generated-paper-trgs",
    oneFilePerComponent = true
  ).generate(new TrGsSpatialEngine(
    GustavsonTileConfig(TrapezoidConfig.paper), wideOutput = true))
}

object GeneratePaperTrGsSpatialRowScheduler extends App {
  SpinalConfig(
    mode = Verilog,
    targetDirectory = "generated-paper-trgs-scheduler",
    oneFilePerComponent = true
  ).generate(new TrGsSpatialRowScheduler(
    GustavsonTileConfig(TrapezoidConfig.paper), wideOutput = true))
}
