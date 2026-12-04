package trapezoid

import spinal.core._

/** Route [zero x C, rightChild x C] left by any 0..2C-1 positions.
  * Only C distinct data sources exist. Rotate those C entries, then mask each
  * output using the full (non-wrapping) source address. This also implements
  * arbitrary mapper-programmed shifts, not only the natural compact shift.
  * segmentStart is rebuilt by the parent node and is not routed here.
  */
object MrnRightChildRoute {
  def apply(cfg: TrapezoidConfig, entries: Seq[PERowReducedProduct],
      shift: UInt, dropHead: Bool): IndexedSeq[PERowReducedProduct] = {
    val capacity = entries.size
    require(capacity > 0 && (capacity & (capacity - 1)) == 0)
    require(shift.getWidth == log2Up(2 * capacity))
    val boundaryWidth = PERowMrnBoundary(cfg).getBitsWidth
    val stages = Array.fill(log2Up(capacity) + 1)(
      Vec(Bits((boundaryWidth + 1) bits), capacity))
    for (position <- 0 until capacity) {
      val data = PERowMrnBoundary(cfg)
      data.assignEntry(entries(position))
      val valid = entries(position).valid &&
        (if (position == 0) !dropHead else True)
      stages(0)(position) := valid.asBits ## data.asBits
    }
    for (stage <- 0 until log2Up(capacity); position <- 0 until capacity) {
      val source = (position + (1 << stage)) % capacity
      stages(stage + 1)(position) := Mux(shift(stage),
        stages(stage)(source), stages(stage)(position))
    }
    // Share the threshold decoder across outputs; no per-output address
    // adder is needed. Unreachable inputs remain zero even for invalid lanes.
    val below = (1 until 2 * capacity).map(threshold =>
      shift < U(threshold, shift.getWidth bits))
    (0 until 2 * capacity).map { position =>
      val lowerBound = if (position < capacity)
        !below(capacity - position - 1) else True
      val upperBound = if (position == 0) True
        else below(2 * capacity - position - 1)
      val reachable = lowerBound && upperBound
      val selected = stages.last(position % capacity)
      val data = PERowMrnBoundary(cfg)
      data.assignFromBits(selected(boundaryWidth - 1 downto 0))
      val result = PERowReducedProduct(cfg)
      result.segmentStart := False
      result.valid := reachable && selected(boundaryWidth)
      result.row := Mux(reachable, data.row, U(0, cfg.coordinateWidth bits))
      result.column := Mux(reachable, data.column, U(0, cfg.coordinateWidth bits))
      result.destinationBank := Mux(reachable, data.destinationBank,
        U(0, cfg.localBankIndexWidth bits))
      result.destinationWordOffset := Mux(reachable, data.destinationWordOffset,
        U(0, cfg.localWordIndexWidth bits))
      result.value := Mux(reachable, data.value, S(0, cfg.accumulatorWidth bits))
      result
    }
  }
}
