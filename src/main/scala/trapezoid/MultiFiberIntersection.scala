package trapezoid

import spinal.core._
import spinal.lib._

/** Paper Fig. 11's multi-fiber intersection unit (MFIU).
  *
  * All A/B masks are intersected pairwise.  Effectual computations are
  * compacted into monotonically numbered MAC routes.  The value indices are
  * ranks within each compressed fiber, which is the logical result of the
  * shift unit in Fig. 12.
  */
class MultiFiberIntersection(cfg: TrapezoidConfig) extends Component {
  require(cfg.macLanes == cfg.distributionWidth,
    "MFIU Benes source packing requires a power-of-two MAC count")
  private val folded = cfg.foldMfiu
  private val parallelRows = if (folded) 1 else cfg.maxFibers
  private val pairCount = parallelRows * cfg.maxFibers
  private val routeValidOffset = 0
  private val routeAFiberOffset = routeValidOffset + 1
  private val routeBFiberOffset = routeAFiberOffset + cfg.fiberIndexWidth
  private val routeCoordinateOffset = routeBFiberOffset + cfg.fiberIndexWidth
  private val routeAValueOffset = routeCoordinateOffset + cfg.fiberValueIndexWidth
  private val routeBValueOffset = routeAValueOffset + cfg.fiberValueIndexWidth
  private val routeASourceOffset = if (folded) routeCoordinateOffset
    else routeBValueOffset + cfg.fiberValueIndexWidth
  private val routeBSourceOffset = routeASourceOffset + cfg.macLaneIndexWidth
  private val routeWidth = routeBSourceOffset + cfg.macLaneIndexWidth
  private val sourceValidOffset = 0
  private val sourceValueOffset = sourceValidOffset + 1
  private val sourceWidth = sourceValueOffset + cfg.dataWidth

  private case class CompactedEntries(entries: Vector[Bits], count: UInt)

  private def spreadSourceIndex(index: UInt): UInt = {
    val width = cfg.macLaneIndexWidth
    if (width == 7) {
      (index(4 downto 3) ## index(6 downto 5) ##
        index(2 downto 0)).asUInt
    } else {
      (index(width - 2 downto 0) ## index(width - 1)).asUInt
    }
  }

  private def compactedSourceIndex(physicalLane: Int): Int = {
    if (cfg.macLaneIndexWidth == 7) {
      val low = physicalLane & 0x7
      val middle = (physicalLane >> 3) & 0x3
      val high = (physicalLane >> 5) & 0x3
      low | (high << 3) | (middle << 5)
    } else {
      (physicalLane % 2) * (cfg.macLanes / 2) + physicalLane / 2
    }
  }

  private def parallelPrefix(values: Seq[UInt]): Seq[UInt] = {
    var level = values.map(_.resize(cfg.matchCountWidth))
    var distance = 1
    while (distance < values.length) {
      val previous = level
      level = previous.indices.map { index =>
        if (index >= distance) {
          (previous(index) + previous(index - distance)).resize(cfg.matchCountWidth)
        } else {
          previous(index)
        }
      }
      distance *= 2
    }
    level
  }

  // Shared shift decode across the entries. Explicit wires bound the
  // expression DAG traversed by Spinal during elaboration.
  private def shiftEntries(entries: Vector[Bits], count: UInt,
      capacity: Int, width: Int): Vector[Bits] = {
    val zero = B(0, width bits)
    var shifted = entries.padTo(capacity, zero)
    for (bit <- 0 until log2Up(capacity)) {
      val previous = shifted
      val distance = 1 << bit
      shifted = Vector.tabulate(capacity) { i =>
        val selected = Bits(width bits)
        selected := Mux(count(bit), if (i < distance) zero else previous(i - distance), previous(i))
        selected
      }
    }
    shifted
  }

  /** Stable hierarchical compaction of pair-major route candidates.
    *
    * Each node concatenates two already compacted streams by shifting the
    * right stream by the number of valid entries on the left. The barrel
    * stages avoid the old output-lane by candidate all-to-all comparison.
    */
  private def compactEntries(
      inputs: IndexedSeq[Bits],
      entryWidth: Int,
      capacityLimit: Int = cfg.macLanes): CompactedEntries = {
    require(inputs.nonEmpty)
    if (inputs.length == 1) {
      val count = UInt(cfg.matchCountWidth bits)
      count := inputs.head(0).asUInt.resize(cfg.matchCountWidth)
      CompactedEntries(Vector(inputs.head), count)
    } else {
      val split = inputs.length / 2
      val left = compactEntries(inputs.take(split), entryWidth, capacityLimit)
      val right = compactEntries(inputs.drop(split), entryWidth, capacityLimit)
      val capacity = scala.math.min(capacityLimit,
        left.entries.length + right.entries.length)
      val storedCountWidth = log2Up(capacity + 1)
      val leftStoredCount = UInt(storedCountWidth bits)
      val leftFillsOutput = left.count >= capacity
      leftStoredCount := Mux(leftFillsOutput,
        U(capacity, storedCountWidth bits), left.count.resize(storedCountWidth))

      val zeroEntry = B(0, entryWidth bits)
      val shiftedRight = shiftEntries(right.entries, leftStoredCount, capacity, entryWidth)
      val entries = Vector.tabulate(capacity) { index =>
        val leftEntry = if (index < left.entries.length) left.entries(index)
          else zeroEntry
        val selected = Bits(entryWidth bits)
        selected := Mux(leftFillsOutput ||
          U(index, storedCountWidth bits) < leftStoredCount,
          leftEntry, shiftedRight(index))
        selected
      }
      val count = UInt(cfg.matchCountWidth bits)
      count := (left.count + right.count).resize(cfg.matchCountWidth)
      CompactedEntries(entries, count)
    }
  }

  val io = new Bundle {
    val run = if (folded) in Bool() else null
    val complete = if (folded) out Bool() else null
    val consume = if (folded) in Bool() else null
    val aValid = in Vec(Bool(), cfg.maxFibers)
    val aMask = in Vec(Bits(cfg.fiberWidth bits), cfg.maxFibers)
    val aValues = in Vec(
      Vec(SInt(cfg.dataWidth bits), cfg.fiberWidth), cfg.maxFibers)
    val bValid = in Vec(Bool(), cfg.maxFibers)
    val bMask = in Vec(Bits(cfg.fiberWidth bits), cfg.maxFibers)
    val bValues = in Vec(
      Vec(SInt(cfg.dataWidth bits), cfg.fiberWidth), cfg.maxFibers)
    val routes = out Vec(IntersectionRoute(cfg), cfg.macLanes)
    val aSourceValid = out Bits(cfg.macLanes bits)
    val aSources = out Vec(SInt(cfg.dataWidth bits), cfg.macLanes)
    val bSourceValid = out Bits(cfg.macLanes bits)
    val bSources = out Vec(SInt(cfg.dataWidth bits), cfg.macLanes)
    val count = out UInt(cfg.matchCountWidth bits)
    val overflow = out Bool()
  }

  if (cfg.packMatchedOperands) buildMatchedOperands()
  else if (cfg.pairScanMfiu) buildPaired()
  else new Original

  private def buildMatchedOperands(): Unit = {
    val pairs = cfg.maxFibers * cfg.maxFibers
    val live = Bits(pairs bits)
    for (row <- 0 until cfg.maxFibers; column <- 0 until cfg.maxFibers) {
      live(row * cfg.maxFibers + column) := io.aValid(row) && io.bValid(column) &&
        (io.aMask(row) & io.bMask(column)).orR
    }
    val visited = Reg(Bits(pairs bits)) init 0
    val pending = live & ~visited
    val selected = OHMasking.first(pending)
    val pair = OHToUInt(selected)
    val row = pair.takeHigh(cfg.fiberIndexWidth).asUInt
    val column = pair.takeLow(cfg.fiberIndexWidth).asUInt
    val aMask = io.aMask(row)
    val bMask = io.bMask(column)
    val common = aMask & bMask
    val done = RegInit(False)
    val count = Reg(UInt(cfg.matchCountWidth bits)) init 0
    val step = io.run && !done && !io.consume
    val append = step && pending.orR
    val baseWidth = cfg.macLaneIndexWidth + 1
    val base = Mux(count >= cfg.macLanes, U(cfg.macLanes, baseWidth bits), count.resize(baseWidth))

    def stage[T <: Data](value: T): T =
      if (cfg.timingCuts) RegNextWhen(value, append) else value

    val packValid = if (cfg.timingCuts) {
      val valid = RegInit(False)
      when(step) { valid := append }
      when(io.consume) { valid := False }
      step && valid
    } else append
    val packCommon = stage(common)
    val packBase = stage(base)
    val packPair = stage(pair)

    def pack(mask: Bits, values: Vec[SInt]): RankPack = {
      val select = new RankPack(1, cfg.fiberWidth)
      select.io.base := 0
      select.io.valid := stage(mask)
      select.io.data := packCommon
      val packed = new RankPack(cfg.dataWidth, cfg.macLanes)
      packed.io.base := packBase
      packed.io.valid := select.io.write & select.io.packedData
      packed.io.data := stage(values.asBits)
      packed
    }
    val packedA = pack(aMask, io.aValues(row))
    val packedB = pack(bMask, io.bValues(column))
    val aWords = packedA.io.packedData.subdivideIn(cfg.dataWidth bits)
    val bWords = packedB.io.packedData.subdivideIn(cfg.dataWidth bits)
    when(append) {
      visited := visited | selected
      count := count + CountOne(common).resize(cfg.matchCountWidth)
    }
    when(step) {
      done := (if (cfg.timingCuts) !pending.orR else !(pending & ~selected).orR)
    }
    when(io.consume) {
      visited := 0
      count := 0
      done := False
    }
    io.complete := done
    io.count := count
    io.overflow := count > cfg.macLanes

    for (lane <- 0 until cfg.macLanes) {
      val physical = StaticBenesControls.spreadSourceIndex(cfg.distributionWidth, lane)
      val storedA = Reg(SInt(cfg.dataWidth bits))
      val storedB = Reg(SInt(cfg.dataWidth bits))
      val storedPair = Reg(UInt(log2Up(pairs) bits))
      when(packValid && packedA.io.write(lane)) {
        storedA := aWords(lane).asSInt
        storedB := bWords(lane).asSInt
        storedPair := packPair
      }
      val route = io.routes(lane)
      route.valid := count > lane
      route.aFiber := storedPair.takeHigh(cfg.fiberIndexWidth).asUInt
      route.bFiber := storedPair.takeLow(cfg.fiberIndexWidth).asUInt
      route.aSourceIndex := physical
      route.bSourceIndex := physical
      io.aSourceValid(physical) := route.valid
      io.bSourceValid(physical) := route.valid
      io.aSources(physical) := storedA
      io.bSources(physical) := storedB
    }
  }

  private def buildPaired(): Unit = {
    val scan = new PairScan
    scan.io.run := io.run
    scan.io.consume := io.consume
    io.complete := scan.io.complete
    val a = Vec(io.aMask.indices.map(i => io.aMask(i) & B(128 bits, default -> io.aValid(i))))
    val b = Vec(io.bMask.indices.map(i => io.bMask(i) & B(128 bits, default -> io.bValid(i))))
    scan.io.a := a
    scan.io.b := b
    val unionA = a.reduce(_ | _)
    val unionB = b.reduce(_ | _)
    val partA = Vec(a.map(_ & unionB))
    val partB = Vec(b.map(_ & unionA))

    // Clipping affects writes only. The full pair count below drives retry.
    def clip(n: UInt): UInt = Mux(n >= 128, U(128, 8 bits), n.resize(8))
    def sources(sel: Bits, masks: Vec[Bits], participating: Vec[Bits],
                values: Vec[Vec[SInt]], valid: Bits, output: Vec[SInt]): Unit = {
      val cursor = Reg(UInt(8 bits)) init 0
      val activity = new RankPack(1)
      activity.io.base := 0
      // MuxOH has no zero-select guarantee when this cursor finishes first.
      activity.io.valid := Mux(sel.orR, MuxOH(sel, masks), B(0, 128 bits))
      activity.io.data := MuxOH(sel, participating)
      val source = new RankPack(cfg.dataWidth)
      source.io.base := cursor
      source.io.valid := activity.io.write & activity.io.packedData
      source.io.data := MuxOH(sel, values.map(_.asBits))
      val words = source.io.packedData.subdivideIn(cfg.dataWidth bits)
      val stored = Vec.fill(128)(Reg(SInt(cfg.dataWidth bits)))
      when(scan.io.step) { cursor := clip(cursor +^ source.io.count) }
      when(io.consume) { cursor := 0 }
      for (i <- 0 until 128) {
        when(scan.io.step && source.io.write(i)) { stored(i) := words(i).asSInt }
        val index = compactedSourceIndex(i)
        valid(i) := cursor > index
        output(i) := Mux(valid(i), stored(index), S(0, cfg.dataWidth bits))
      }
    }
    sources(scan.io.sourceA, a, partA, io.aValues, io.aSourceValid, io.aSources)
    sources(scan.io.sourceB, b, partB, io.bValues, io.bSourceValid, io.bSources)

    // Route and source cursors need not point at the same fiber. Compute
    // absolute source ranks from all participating masks, modulo 128 as in
    // the wide MFIU (indices beyond 127 only occur on discarded overflow).
    def offsets(part: Vec[Bits]) = part.take(3).scanLeft(U(0, 7 bits)) {
      (base, mask) => base + CountOne(mask).resize(7)
    }
    val bBases = offsets(partB)
    val aSel = scan.io.routeA
    val aMask = MuxOH(aSel, partA)
    val aRanks = RankPrefix(aMask, MuxOH(aSel, offsets(partA)))
    val wordWidth = 2 * (cfg.fiberIndexWidth + cfg.macLaneIndexWidth)
    def packRoutes(bSel: Bits, base: UInt): RankPack = {
      val bMask = MuxOH(bSel, partB)
      val bRanks = RankPrefix(bMask, MuxOH(bSel, bBases))
      val pair = OHToUInt(aSel).asBits ## OHToUInt(bSel).asBits
      val pack = new RankPack(wordWidth)
      pack.io.valid := Mux(bSel.orR, aMask & bMask, B(0, 128 bits))
      pack.io.base := base
      pack.io.data := Vector.tabulate(128)(k =>
        pair ## aRanks(k).asBits ## bRanks(k).asBits).asBits
      pack
    }
    val count = Reg(UInt(cfg.matchCountWidth bits)) init 0
    val first = packRoutes(scan.io.firstB, clip(count))
    val afterFirst = count + first.io.count.resize(cfg.matchCountWidth)
    val second = packRoutes(scan.io.secondB, clip(afterFirst))
    when(scan.io.step) { count := afterFirst + second.io.count.resize(cfg.matchCountWidth) }
    when(io.consume) { count := 0 }
    io.count := count
    io.overflow := count > cfg.macLanes
    val firstWords = first.io.packedData.subdivideIn(wordWidth bits)
    val secondWords = second.io.packedData.subdivideIn(wordWidth bits)
    for (i <- 0 until 128) {
      val word = Reg(Bits(wordWidth bits))
      when(scan.io.step && (first.io.write(i) || second.io.write(i))) {
        word := Mux(first.io.write(i), firstWords(i), secondWords(i))
      }
      val route = io.routes(i)
      route.valid := count > i
      route.aFiber := word(17 downto 16).asUInt
      route.bFiber := word(15 downto 14).asUInt
      route.aSourceIndex := spreadSourceIndex(word(13 downto 7).asUInt)
      route.bSourceIndex := spreadSourceIndex(word(6 downto 0).asUInt)
    }
  }

  private class Original extends Area {
  // The FIFO head remains stable until consume. Scan only live A fibers
  // in ascending order. An empty command completes in one step.
  private val scan = if (folded) new Area {
    val visited = Reg(Bits(cfg.maxFibers bits)) init 0
    val available = io.aValid.asBits & ~visited
    val next = OHMasking.first(available)
    val index = if (cfg.maxFibers == 1) U(0, 1 bits) else OHToUInt(next)
    val mask = MuxOH(next, io.aMask)
    val done = RegInit(False)
    val step = io.run && !done
    when(step) {
      visited := visited | next
      done := !(available & ~next).orR
    }
    when(io.consume) {
      visited := 0
      done := False
    }
    io.complete := done
  } else null

  val pairMasks = Vec(Bits(cfg.fiberWidth bits), pairCount)
  for (a <- 0 until parallelRows; b <- 0 until cfg.maxFibers) {
    val valid = if (folded) scan.next.orR else io.aValid(a)
    val mask = if (folded) scan.mask else io.aMask(a)
    pairMasks(a * cfg.maxFibers + b) := Mux(valid && io.bValid(b),
      mask & io.bMask(b), B(0, cfg.fiberWidth bits))
  }

  // Only the original diagnostic route format exports compressed-value ranks.
  private def valueRanks(masks: Vec[Bits]) = if (!folded) {
    Vector.tabulate(cfg.maxFibers) { fiber =>
      val prefix = parallelPrefix((0 until cfg.fiberWidth).map(i => masks(fiber)(i).asUInt))
      Vector.tabulate(cfg.fiberWidth)(i => if (i == 0) U(0, cfg.fiberValueIndexWidth bits)
        else prefix(i - 1).resize(cfg.fiberValueIndexWidth))
    }
  } else Vector.empty
  private val aValueRanks = valueRanks(io.aMask)
  private val bValueRanks = valueRanks(io.bMask)

  // Participation and source numbering always span the entire command.
  val aCoordinateUnion = (0 until cfg.maxFibers).map { fiber =>
    Mux(io.aValid(fiber), io.aMask(fiber), B(0, cfg.fiberWidth bits))
  }.reduce(_ | _)
  val bCoordinateUnion = (0 until cfg.maxFibers).map { fiber =>
    Mux(io.bValid(fiber), io.bMask(fiber), B(0, cfg.fiberWidth bits))
  }.reduce(_ | _)
  val aParticipatingMasks = Vec(Bits(cfg.fiberWidth bits), cfg.maxFibers)
  val bParticipatingMasks = Vec(Bits(cfg.fiberWidth bits), cfg.maxFibers)
  val aParticipatingRanks = Vec(
    Vec(UInt(cfg.fiberValueIndexWidth bits), cfg.fiberWidth), cfg.maxFibers)
  val bParticipatingRanks = Vec(
    Vec(UInt(cfg.fiberValueIndexWidth bits), cfg.fiberWidth), cfg.maxFibers)
  val aSourceOffsets = Vec(UInt(cfg.matchCountWidth bits), cfg.maxFibers)
  val bSourceOffsets = Vec(UInt(cfg.matchCountWidth bits), cfg.maxFibers)

  for (fiber <- 0 until cfg.maxFibers) {
    aParticipatingMasks(fiber) := Mux(io.aValid(fiber),
      io.aMask(fiber) & bCoordinateUnion, B(0, cfg.fiberWidth bits))
    bParticipatingMasks(fiber) := Mux(io.bValid(fiber),
      io.bMask(fiber) & aCoordinateUnion, B(0, cfg.fiberWidth bits))
    val aPrefix = parallelPrefix((0 until cfg.fiberWidth).map { coordinate =>
      aParticipatingMasks(fiber)(coordinate).asUInt.resize(cfg.matchCountWidth)
    })
    val bPrefix = parallelPrefix((0 until cfg.fiberWidth).map { coordinate =>
      bParticipatingMasks(fiber)(coordinate).asUInt.resize(cfg.matchCountWidth)
    })
    aParticipatingRanks(fiber)(0) := 0
    bParticipatingRanks(fiber)(0) := 0
    for (coordinate <- 1 until cfg.fiberWidth) {
      aParticipatingRanks(fiber)(coordinate) := aPrefix(coordinate - 1).resized
      bParticipatingRanks(fiber)(coordinate) := bPrefix(coordinate - 1).resized
    }
    if (fiber == 0) {
      aSourceOffsets(fiber) := 0
      bSourceOffsets(fiber) := 0
    } else {
      aSourceOffsets(fiber) := (aSourceOffsets(fiber - 1) +
        CountOne(aParticipatingMasks(fiber - 1))).resized
      bSourceOffsets(fiber) := (bSourceOffsets(fiber - 1) +
        CountOne(bParticipatingMasks(fiber - 1))).resized
    }
  }

  private val packedActivityWidth = 2
  private val packedActivityValidOffset = 0
  private val packedActivityValueOffset = 1
  private val aPackedActivity = (0 until cfg.maxFibers).map { fiber =>
    val candidates = (0 until cfg.fiberWidth).map { coordinate =>
      val entry = Bits(packedActivityWidth bits)
      entry(packedActivityValidOffset) := io.aValid(fiber) &&
        io.aMask(fiber)(coordinate)
      entry(packedActivityValueOffset) :=
        aParticipatingMasks(fiber)(coordinate)
      entry
    }
    compactEntries(candidates, packedActivityWidth, cfg.fiberWidth).entries
  }
  private val bPackedActivity = (0 until cfg.maxFibers).map { fiber =>
    val candidates = (0 until cfg.fiberWidth).map { coordinate =>
      val entry = Bits(packedActivityWidth bits)
      entry(packedActivityValidOffset) := io.bValid(fiber) &&
        io.bMask(fiber)(coordinate)
      entry(packedActivityValueOffset) :=
        bParticipatingMasks(fiber)(coordinate)
      entry
    }
    compactEntries(candidates, packedActivityWidth, cfg.fiberWidth).entries
  }

  private val aSourceCandidates = for {
    fiber <- 0 until cfg.maxFibers
    valueIndex <- 0 until cfg.fiberWidth
  } yield {
    val source = Bits(sourceWidth bits)
    source := 0
    source(sourceValidOffset) :=
      aPackedActivity(fiber)(valueIndex)(packedActivityValidOffset) &&
        aPackedActivity(fiber)(valueIndex)(packedActivityValueOffset)
    source(sourceValueOffset + cfg.dataWidth - 1 downto sourceValueOffset) :=
      io.aValues(fiber)(valueIndex).asBits
    source
  }
  private val bSourceCandidates = for {
    fiber <- 0 until cfg.maxFibers
    valueIndex <- 0 until cfg.fiberWidth
  } yield {
    val source = Bits(sourceWidth bits)
    source := 0
    source(sourceValidOffset) :=
      bPackedActivity(fiber)(valueIndex)(packedActivityValidOffset) &&
        bPackedActivity(fiber)(valueIndex)(packedActivityValueOffset)
    source(sourceValueOffset + cfg.dataWidth - 1 downto sourceValueOffset) :=
      io.bValues(fiber)(valueIndex).asBits
    source
  }
  private val compactedASources = compactEntries(aSourceCandidates, sourceWidth)
  private val compactedBSources = compactEntries(bSourceCandidates, sourceWidth)
  require(compactedASources.entries.length == cfg.macLanes)
  require(compactedBSources.entries.length == cfg.macLanes)

  for (lane <- 0 until cfg.macLanes) {
    val compactedIndex = compactedSourceIndex(lane)
    val aSource = compactedASources.entries(compactedIndex)
    val bSource = compactedBSources.entries(compactedIndex)
    io.aSourceValid(lane) := aSource(sourceValidOffset)
    io.bSourceValid(lane) := bSource(sourceValidOffset)
    io.aSources(lane) := Mux(aSource(sourceValidOffset),
      aSource(sourceValueOffset + cfg.dataWidth - 1 downto
        sourceValueOffset).asSInt,
      S(0, cfg.dataWidth bits))
    io.bSources(lane) := Mux(bSource(sourceValidOffset),
      bSource(sourceValueOffset + cfg.dataWidth - 1 downto
        sourceValueOffset).asSInt,
      S(0, cfg.dataWidth bits))
  }

  // Share one selected A rank per coordinate across all B fibers.
  private val aRanks = Vector.tabulate(parallelRows, cfg.fiberWidth) { (a, k) =>
    val ranks = (0 until cfg.maxFibers).map { i =>
      (aSourceOffsets(i) + aParticipatingRanks(i)(k)).resize(cfg.macLaneIndexWidth)
    }
    if (folded) MuxOH(scan.next, ranks) else ranks(a)
  }
  private val candidates = for {
    a <- 0 until parallelRows
    b <- 0 until cfg.maxFibers
    coordinate <- 0 until cfg.fiberWidth
  } yield {
    val aIndex = if (folded) scan.index else U(a, cfg.fiberIndexWidth bits)
    val bRank = (bSourceOffsets(b) + bParticipatingRanks(b)(coordinate))
      .resize(cfg.macLaneIndexWidth)
    val extra = if (folded) B(0, 0 bits) else
      bValueRanks(b)(coordinate).asBits ## aValueRanks(a)(coordinate).asBits ##
        B(coordinate, cfg.fiberValueIndexWidth bits)
    val route = Bits(routeWidth bits)
    route := bRank.asBits ## aRanks(a)(coordinate).asBits ## extra ##
      B(b, cfg.fiberIndexWidth bits) ## aIndex.asBits ##
      pairMasks(a * cfg.maxFibers + b)(coordinate)
    route
  }
  private val compacted = compactEntries(candidates, routeWidth)
  require(compacted.entries.length == cfg.macLanes)
  private val result = if (folded) {
    val count = Reg(UInt(cfg.matchCountWidth bits)) init 0
    val entries = Vector.fill(cfg.macLanes)(Reg(Bits(routeWidth bits)))
    val shifted = shiftEntries(compacted.entries, count, cfg.macLanes, routeWidth)
    when(scan.step) {
      count := count + compacted.count
      for (lane <- entries.indices) {
        // Once full, keep counting but never wrap the write position.
        when(count <= lane && shifted(lane)(0)) { entries(lane) := shifted(lane) }
      }
    }
    when(io.consume) { count := 0 }
    CompactedEntries(entries, count)
  } else compacted
  io.count := result.count
  io.overflow := result.count > cfg.macLanes

  for (lane <- 0 until cfg.macLanes) {
    val route = result.entries(lane)
    io.routes(lane).valid := (if (folded) result.count > lane else route(routeValidOffset))
    io.routes(lane).aFiber := route(
      routeAFiberOffset + cfg.fiberIndexWidth - 1 downto routeAFiberOffset).asUInt
    io.routes(lane).bFiber := route(
      routeBFiberOffset + cfg.fiberIndexWidth - 1 downto routeBFiberOffset).asUInt
    if (!folded) {
      io.routes(lane).coordinate := route(
        routeCoordinateOffset + cfg.fiberValueIndexWidth - 1 downto
          routeCoordinateOffset).asUInt
      io.routes(lane).aValueIndex := route(
        routeAValueOffset + cfg.fiberValueIndexWidth - 1 downto
          routeAValueOffset).asUInt
      io.routes(lane).bValueIndex := route(
        routeBValueOffset + cfg.fiberValueIndexWidth - 1 downto
          routeBValueOffset).asUInt
    }
    io.routes(lane).aSourceIndex := spreadSourceIndex(route(
      routeASourceOffset + cfg.macLaneIndexWidth - 1 downto
        routeASourceOffset).asUInt)
    io.routes(lane).bSourceIndex := spreadSourceIndex(route(
      routeBSourceOffset + cfg.macLaneIndexWidth - 1 downto
        routeBSourceOffset).asUInt)
  }
  }
}

/** Direct multicast crossbar implemented as one balanced selector per output.
  *
  * The MFIU/shift path presents at most `macLanes` contiguous source values.
  * Keeping source packing outside this block matches the interface expected by
  * either distribution fabric and avoids selecting directly from maxFibers
  * complete compressed-value arrays at every MAC lane. Every output selects
  * independently, so repeated source indices need no global routing solver.
  */
class OperandDistributionNetwork(cfg: TrapezoidConfig) extends Component {
  private def selectValue(values: Seq[SInt], index: UInt): SInt = {
    var level = values.toVector
    var bit = 0
    while (level.length > 1) {
      val previous = level
      level = Vector.tabulate(previous.length / 2) { pair =>
        Mux(index(bit), previous(pair * 2 + 1), previous(pair * 2))
      }
      bit += 1
    }
    level.head
  }

  private def selectValid(values: Seq[Bool], index: UInt): Bool = {
    var level = values.toVector
    var bit = 0
    while (level.length > 1) {
      val previous = level
      level = Vector.tabulate(previous.length / 2) { pair =>
        Mux(index(bit), previous(pair * 2 + 1), previous(pair * 2))
      }
      bit += 1
    }
    level.head
  }

  val io = new Bundle {
    val sources = in Vec(SInt(cfg.dataWidth bits), cfg.macLanes)
    val sourceValid = in Bits(cfg.macLanes bits)
    val laneValid = in Bits(cfg.macLanes bits)
    val sourceIndex = in Vec(UInt(cfg.macLaneIndexWidth bits), cfg.macLanes)
    val outputs = out Vec(SInt(cfg.dataWidth bits), cfg.macLanes)
    val routeError = out Bool()
  }

  // A power-of-two radix tree makes the fan-in and logic depth explicit. The
  // input vector is padded with invalid sources when macLanes is not a power
  // of two; an out-of-range route therefore becomes a route error.
  private val paddedSources = Vector.tabulate(cfg.distributionWidth) { index =>
    if (index < cfg.macLanes) io.sources(index)
    else S(0, cfg.dataWidth bits)
  }
  private val paddedSourceValid = Vector.tabulate(cfg.distributionWidth) { index =>
    if (index < cfg.macLanes) io.sourceValid(index) else False
  }

  val laneErrors = Bits(cfg.macLanes bits)
  for (lane <- 0 until cfg.macLanes) {
    val selectedValid = selectValid(paddedSourceValid, io.sourceIndex(lane))
    val selectedValue = selectValue(paddedSources, io.sourceIndex(lane))
    laneErrors(lane) := io.laneValid(lane) && !selectedValid
    io.outputs(lane) := Mux(io.laneValid(lane) && selectedValid,
      selectedValue, S(0, cfg.dataWidth bits))
  }
  io.routeError := laneErrors.orR
}

/** Programmable multicast Benes fabric used by the paper-style distribution
  * network. Each 2x2 switch has an independent select bit per output, so a
  * source can be copied to multiple destinations. The control generator is a
  * separate block because its stateful routing algorithm is not part of the
  * data path.
  */
class BenesDistributionFabric(cfg: TrapezoidConfig) extends Component {
  private val piped = cfg.pipelineBenes
  private val fabricWidth = cfg.distributionWidth
  private val controlWidth = cfg.benesControlWidth
  private val payloadWidth = cfg.dataWidth + 1

  val io = new Bundle {
    val advance = if (piped) in Bool() else null
    val sources = in Vec(Bits(payloadWidth bits), cfg.macLanes)
    val controls = in Bits(controlWidth bits)
    val outputs = out Vec(Bits(payloadWidth bits), cfg.macLanes)
  }

  // Width 8 spans the central five switch levels. The enclosing
  // subnets' return selects must cross both register boundaries too.
  private def route(data: Vector[Bits], bits: Vector[Bool]): Vector[Bits] = {
    val middle = piped && data.length == 8
    val inputs = if (middle) data.map(x => RegNextWhen(x, io.advance)) else data
    val controls = if (middle) bits.map(x => RegNextWhen(x, io.advance)) else bits
    val result = switches(inputs, controls)
    if (middle) result.map(x => RegNextWhen(x, io.advance)) else result
  }

  private def switches(inputs: Vector[Bits], controls: Vector[Bool]): Vector[Bits] = {
    require(inputs.nonEmpty && (inputs.length & (inputs.length - 1)) == 0)
    if (inputs.length == 1) {
      inputs
    } else if (inputs.length == 2) {
      Vector(
        Mux(controls(0), inputs(1), inputs(0)),
        Mux(controls(1), inputs(1), inputs(0)))
    } else {
      val width = inputs.length
      val firstControls = controls.take(width)
      val subnetWidth = width / 2
      val subnetLevels = 2 * log2Up(subnetWidth) - 1
      val subnetControlWidth = subnetWidth * subnetLevels
      val firstHorizontal = Vector.tabulate(subnetWidth) { switch =>
        Mux(firstControls(switch * 2), inputs(switch * 2 + 1),
          inputs(switch * 2))
      }
      val firstDiagonal = Vector.tabulate(subnetWidth) { switch =>
        Mux(firstControls(switch * 2 + 1), inputs(switch * 2 + 1),
          inputs(switch * 2))
      }
      val upperControls = controls.slice(width, width + subnetControlWidth)
      val lowerControls = controls.slice(width + subnetControlWidth,
        width + subnetControlWidth * 2)
      val upper = route(firstHorizontal, upperControls)
      val lower = route(firstDiagonal, lowerControls)
      val lastControls = controls.takeRight(width)
      Vector.tabulate(width) { output =>
        val switch = output / 2
        val raw = lastControls(output)
        val select = if (piped && width > 8)
          RegNextWhen(RegNextWhen(raw, io.advance), io.advance) else raw
        Mux(select, lower(switch), upper(switch))
      }
    }
  }

  private val paddedSources = Vector.tabulate(fabricWidth) { index =>
    if (index < cfg.macLanes) io.sources(index)
    else B(0, payloadWidth bits)
  }
  private val routed = route(paddedSources, (0 until controlWidth)
    .map(io.controls(_)).toVector)
  for (index <- 0 until cfg.macLanes) {
    io.outputs(index) := routed(index)
  }
}

/** Generates a Benes schedule that broadcasts one selected source to every
  * output. This is the common multicast case when one compressed operand is
  * reused by several effectual products.
  */
class BenesBroadcastControlGenerator(cfg: TrapezoidConfig) extends Component {
  val io = new Bundle {
    val sourceIndex = in UInt(cfg.macLaneIndexWidth bits)
    val controls = out Bits(cfg.benesControlWidth bits)
  }

  private def zeroControls(width: Int): Vector[Bool] =
    Vector.fill(width)(False)

  private def broadcastControls(
      width: Int,
      sourceIndex: UInt): Vector[Bool] = {
    require(width >= 1 && (width & (width - 1)) == 0)
    if (width == 1) {
      Vector.empty
    } else if (width == 2) {
      Vector(sourceIndex(0), sourceIndex(0))
    } else {
      val subnetWidth = width / 2
      val pairIndex = sourceIndex(sourceIndex.getWidth - 1 downto 1)
      val first = Vector.tabulate(width) { control =>
        if (control % 2 == 0) {
          val pair = U(control / 2, pairIndex.getWidth bits)
          pairIndex === pair && sourceIndex(0)
        } else {
          False
        }
      }
      val upper = broadcastControls(subnetWidth, pairIndex)
      val subnetLevels = 2 * log2Up(subnetWidth) - 1
      val lower = zeroControls(subnetWidth * subnetLevels)
      val last = zeroControls(width)
      first ++ upper ++ lower ++ last
    }
  }

  private val generated = broadcastControls(cfg.distributionWidth,
    io.sourceIndex)
  require(generated.length == cfg.benesControlWidth)
  for (index <- generated.indices) {
    io.controls(index) := generated(index)
  }
}

/** Stateful multicast routing with explicit component-orientation backtracking. */
class BenesRouteControlGenerator(cfg: TrapezoidConfig)
    extends Component {
  val io = new Bundle {
    val start = slave(Stream(BenesRouteMetadata(cfg)))
    val result = master(Stream(BenesRouteControlResult(cfg)))
    val searchCycles = out UInt(32 bits)
    val backtrackCount = out UInt(32 bits)
  }

  val solver = new BenesRouteControlBlackBox(cfg)
  solver.io.startValid := io.start.valid
  io.start.ready := solver.io.startReady
  solver.io.resultReady := io.result.ready
  io.result.valid := solver.io.resultValid
  solver.io.routeValid := io.start.payload.routeValid
  for (lane <- 0 until cfg.macLanes) {
    solver.io.sourceIndices(
      lane * cfg.macLaneIndexWidth + cfg.macLaneIndexWidth - 1 downto
        lane * cfg.macLaneIndexWidth) :=
      io.start.payload.sourceIndices(lane).asBits
  }
  io.result.payload.controls := solver.io.controls
  io.result.payload.routable := solver.io.routable
  io.searchCycles := solver.io.searchCycles
  io.backtrackCount := solver.io.backtrackCount
}

class BenesRouteControlBlackBox(cfg: TrapezoidConfig) extends BlackBox {
  require(cfg.distributionWidth == cfg.macLanes && cfg.macLanes >= 2)

  addGeneric("LANES", cfg.distributionWidth)
  addGeneric("INDEX_WIDTH", cfg.macLaneIndexWidth)
  addGeneric("STAGES", cfg.benesStageCount)
  addGeneric("CONTROL_WIDTH", cfg.benesControlWidth)
  addGeneric("SEARCH_PARALLELISM",
    if (cfg.benesSearchParallelism == 0) cfg.macLanes else cfg.benesSearchParallelism)
  setDefinitionName("TrapezoidBenesRouteControl")

  val io = new Bundle {
    val clk = in Bool()
    val reset = in Bool()
    val startValid = in Bool()
    val startReady = out Bool()
    val resultValid = out Bool()
    val resultReady = in Bool()
    val routeValid = in Bits(cfg.distributionWidth bits)
    val sourceIndices = in Bits(
      (cfg.distributionWidth * cfg.macLaneIndexWidth) bits)
    val controls = out Bits(cfg.benesControlWidth bits)
    val routable = out Bool()
    val searchCycles = out UInt(32 bits)
    val backtrackCount = out UInt(32 bits)
  }

  noIoPrefix()
  mapClockDomain(clock = io.clk, reset = io.reset)
  addRTLPath("src/main/resources/rtl/TrapezoidBenesRouteControl.sv")
}

class BenesBroadcastRouteControlGenerator(cfg: TrapezoidConfig)
    extends BenesRouteControlGenerator(cfg)

case class BenesRouteMetadata(cfg: TrapezoidConfig) extends Bundle {
  val routeValid = Bits(cfg.macLanes bits)
  val sourceIndices = Vec(UInt(cfg.macLaneIndexWidth bits), cfg.macLanes)
}

/** A command-local pair of A/B distribution metadata. */
case class PERowBenesMetadata(cfg: TrapezoidConfig) extends Bundle {
  val routeValid = Bits(cfg.macLanes bits)
  val aSourceIndices = Vec(UInt(cfg.macLaneIndexWidth bits), cfg.macLanes)
  val bSourceIndices = Vec(UInt(cfg.macLaneIndexWidth bits), cfg.macLanes)
}

case class BenesRouteControlResult(cfg: TrapezoidConfig) extends Bundle {
  val controls = Bits(cfg.benesControlWidth bits)
  val routable = Bool()
}

private[trapezoid] object StaticBenesControls {
  private def solvePermutation(mapping: Vector[Int]): Vector[Boolean] = {
    val width = mapping.length
    require(width >= 1 && (width & (width - 1)) == 0)
    require(mapping.sorted == (0 until width).toVector)
    if (width == 1) {
      Vector.empty
    } else if (width == 2) {
      Vector(mapping(0) == 1, mapping(1) == 1)
    } else {
      val neighbours = Array.fill(width)(
        scala.collection.mutable.ArrayBuffer.empty[Int])
      def connect(left: Int, right: Int): Unit = {
        neighbours(left) += right
        neighbours(right) += left
      }
      for (output <- 0 until width by 2) connect(output, output + 1)
      val sourceOutput = Array.ofDim[Int](width)
      for (output <- 0 until width) sourceOutput(mapping(output)) = output
      for (source <- 0 until width by 2) {
        connect(sourceOutput(source), sourceOutput(source + 1))
      }

      val colors = Array.fill[Option[Boolean]](width)(None)
      for (seed <- 0 until width if colors(seed).isEmpty) {
        val queue = scala.collection.mutable.Queue(seed)
        colors(seed) = Some(false)
        while (queue.nonEmpty) {
          val current = queue.dequeue()
          val nextColor = !colors(current).get
          neighbours(current).foreach { neighbour =>
            colors(neighbour) match {
              case Some(existing) => require(existing == nextColor)
              case None =>
                colors(neighbour) = Some(nextColor)
                queue.enqueue(neighbour)
            }
          }
        }
      }
      val routeColors = colors.map(_.get)
      val half = width / 2
      val firstControls = Vector.tabulate(width) { control =>
        val inputPair = control / 2
        val branch = control % 2 == 1
        val selected = mapping.indices.find { output =>
          mapping(output) / 2 == inputPair && routeColors(output) == branch
        }.get
        mapping(selected) % 2 == 1
      }
      val upperMapping = Vector.tabulate(half) { outputPair =>
        val outputs = Vector(outputPair * 2, outputPair * 2 + 1)
        mapping(outputs.find(output => !routeColors(output)).get) / 2
      }
      val lowerMapping = Vector.tabulate(half) { outputPair =>
        val outputs = Vector(outputPair * 2, outputPair * 2 + 1)
        mapping(outputs.find(output => routeColors(output)).get) / 2
      }
      firstControls ++ solvePermutation(upperMapping) ++
        solvePermutation(lowerMapping) ++ routeColors
    }
  }

  def spreadSourceIndex(width: Int, logicalIndex: Int): Int = {
    val indexWidth = log2Up(width)
    if (indexWidth == 7) {
      val low = logicalIndex & 0x7
      val middle = (logicalIndex >> 3) & 0x3
      val high = (logicalIndex >> 5) & 0x3
      low | (high << 3) | (middle << 5)
    } else {
      val mask = width - 1
      ((logicalIndex << 1) & mask) | (logicalIndex >> (indexWidth - 1))
    }
  }

  def spreadControls(width: Int): BigInt = {
    solvePermutation(Vector.tabulate(width)(spreadSourceIndex(width, _)))
      .zipWithIndex.foldLeft(BigInt(0)) { case (value, (enabled, index)) =>
        if (enabled) value | (BigInt(1) << index) else value
      }
  }
}

class RestrictedBenesRouteControlGenerator(cfg: TrapezoidConfig) extends Component {
  val io = new Bundle {
    val metadata = in(BenesRouteMetadata(cfg))
    val supported = out Bool()
    val controls = out Bits(cfg.benesControlWidth bits)
  }
  val firstValid = OHMasking.first(io.metadata.routeValid)
  val source = UInt(cfg.macLaneIndexWidth bits)
  source := 0
  for (lane <- 0 until cfg.macLanes) {
    when(firstValid(lane)) { source := io.metadata.sourceIndices(lane) }
  }
  val broadcast = (0 until cfg.macLanes).map { lane =>
    !io.metadata.routeValid(lane) || io.metadata.sourceIndices(lane) === source
  }.reduce(_ && _)
  val spread = (0 until cfg.macLanes).map { lane =>
    !io.metadata.routeValid(lane) || io.metadata.sourceIndices(lane) ===
      StaticBenesControls.spreadSourceIndex(cfg.distributionWidth, lane)
  }.reduce(_ && _)
  val broadcastControls = new BenesBroadcastControlGenerator(cfg)
  broadcastControls.io.sourceIndex := source
  io.supported := io.metadata.routeValid.orR && (broadcast || spread)
  io.controls := Mux(broadcast, broadcastControls.io.controls,
    B(StaticBenesControls.spreadControls(cfg.distributionWidth), cfg.benesControlWidth bits))
}

case class RestrictedBenesRouteToken(cfg: TrapezoidConfig) extends Bundle {
  val supported = Bool()
  val broadcast = Bool()
  val sourceIndex = UInt(cfg.macLaneIndexWidth bits)
}

/** Metadata-only control pipeline for the common MFIU route patterns.
  * Broadcast and compacted spread-permutation routes cover the regular sparse
  * cases without carrying the full lane metadata through every stage.
  */
class PipelinedRestrictedBenesRouteControlGenerator(cfg: TrapezoidConfig)
    extends Component {
  addAttribute("verilator hier_block")
  private val width = cfg.distributionWidth
  private val pipelineStages = log2Up(width)
  private val spreadControls = B(
    StaticBenesControls.spreadControls(width), cfg.benesControlWidth bits)

  val io = new Bundle {
    val start = slave(Stream(BenesRouteMetadata(cfg)))
    val startSupported = out Bool()
    val result = master(Stream(BenesRouteControlResult(cfg)))
  }

  val firstValid = OHMasking.first(io.start.payload.routeValid)
  val broadcastSource = UInt(cfg.macLaneIndexWidth bits)
  broadcastSource := 0
  for (lane <- 0 until cfg.macLanes) {
    when(firstValid(lane)) {
      broadcastSource := io.start.payload.sourceIndices(lane)
    }
  }
  val broadcastMismatch = (0 until cfg.macLanes).map { lane =>
    io.start.payload.routeValid(lane) &&
      io.start.payload.sourceIndices(lane) =/= broadcastSource
  }.reduce(_ || _)
  val spreadMismatch = (0 until cfg.macLanes).map { lane =>
    io.start.payload.routeValid(lane) &&
      io.start.payload.sourceIndices(lane) =/=
        StaticBenesControls.spreadSourceIndex(width, lane)
  }.reduce(_ || _)
  val nonEmpty = io.start.payload.routeValid.orR
  val broadcastSupported = nonEmpty && !broadcastMismatch
  val spreadSupported = nonEmpty && !spreadMismatch
  io.startSupported := broadcastSupported || spreadSupported

  val tokenInput = Stream(RestrictedBenesRouteToken(cfg))
  tokenInput.valid := io.start.valid
  tokenInput.payload.supported := io.startSupported
  tokenInput.payload.broadcast := broadcastSupported
  tokenInput.payload.sourceIndex := broadcastSource
  io.start.ready := tokenInput.ready

  var tokenStage = tokenInput.m2sPipe()
  for (_ <- 1 until pipelineStages) tokenStage = tokenStage.m2sPipe()

  val broadcastControls = new BenesBroadcastControlGenerator(cfg)
  broadcastControls.io.sourceIndex := tokenStage.payload.sourceIndex
  io.result.valid := tokenStage.valid
  io.result.payload.controls := Mux(tokenStage.payload.broadcast,
    broadcastControls.io.controls, spreadControls)
  io.result.payload.routable := tokenStage.payload.supported
  tokenStage.ready := io.result.ready
}

/** Compatibility name for the variable-latency request/response solver. */
class PipelinedBenesRouteControlGenerator(cfg: TrapezoidConfig)
    extends BenesRouteControlGenerator(cfg) {
  addAttribute("verilator hier_block")
}

/** Complete source-to-all-lanes multicast path used to validate the runtime
  * Benes control interface independently from the PE-row scheduler.
  */
class BenesBroadcastNetwork(cfg: TrapezoidConfig) extends Component {
  private val payloadWidth = cfg.dataWidth + 1

  val io = new Bundle {
    val sources = in Vec(Bits(payloadWidth bits), cfg.macLanes)
    val sourceIndex = in UInt(cfg.macLaneIndexWidth bits)
    val outputs = out Vec(Bits(payloadWidth bits), cfg.macLanes)
  }

  val controlGenerator = new BenesBroadcastControlGenerator(cfg)
  val fabric = new BenesDistributionFabric(cfg)
  controlGenerator.io.sourceIndex := io.sourceIndex
  if (cfg.pipelineBenes) fabric.io.advance := True
  fabric.io.sources := io.sources
  fabric.io.controls := controlGenerator.io.controls
  io.outputs := fabric.io.outputs
}

/** Chooses the largest prefix (one through four) of B columns that fits in a
  * PE row.  A system scheduler takes the minimum choice over all PE rows.
  */
class DynamicColumnPacker(cfg: TrapezoidConfig) extends Component {
  val io = new Bundle {
    val aValid = in Vec(Bool(), cfg.maxFibers)
    val aMask = in Vec(Bits(cfg.fiberWidth bits), cfg.maxFibers)
    val bValid = in Vec(Bool(), cfg.maxFibers)
    val bMask = in Vec(Bits(cfg.fiberWidth bits), cfg.maxFibers)
    val selectedColumns = out UInt(log2Up(cfg.maxFibers + 1) bits)
    val selectedMatches = out UInt(cfg.matchCountWidth bits)
  }

  val cumulative = Vec(UInt(cfg.matchCountWidth bits), cfg.maxFibers + 1)
  cumulative(0) := 0
  for (b <- 0 until cfg.maxFibers) {
    var columnMatches = U(0, cfg.matchCountWidth bits)
    for (a <- 0 until cfg.maxFibers) {
      val matches = CountOne(io.aMask(a) & io.bMask(b)).resize(cfg.matchCountWidth)
      columnMatches = (columnMatches + Mux(io.aValid(a) && io.bValid(b), matches,
        U(0, cfg.matchCountWidth bits))).resized
    }
    cumulative(b + 1) := cumulative(b) + columnMatches
  }

  io.selectedColumns := 0
  io.selectedMatches := 0
  for (columns <- 1 to cfg.maxFibers) {
    when(cumulative(columns) <= cfg.macLanes) {
      io.selectedColumns := columns
      io.selectedMatches := cumulative(columns)
    }
  }
}
