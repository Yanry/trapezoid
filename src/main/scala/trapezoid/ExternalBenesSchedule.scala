package trapezoid

import scala.collection.mutable

/** Host/mapper code only. No Component, register or route solver is elaborated.
  * A mapping entry is the physical source for that output; -1 means don't care.
  * None means proven unroutable. A search limit throws, never reports UNSAT.
  */
object ExternalBenesSchedule {
  case class Controls(a: BigInt, b: BigInt)

  def controlWidth(lanes: Int): Int = {
    require(lanes >= 2 && (lanes & (lanes - 1)) == 0)
    lanes * (2 * Integer.numberOfTrailingZeros(lanes) - 1)
  }

  /** Recursive bit layout matches BenesDistributionFabric exactly, LSB first:
    * first-stage selects, upper child, lower child, last-stage selects.
    * There are TWO independent bits per 2x2 switch (multicast is supported).
    */
  def evaluate(inputs: Vector[Int], controls: BigInt): Vector[Int] = {
    val width = inputs.size
    controlWidth(width)
    require(controls >= 0 && controls.bitLength <= controlWidth(width))
    if (width == 2) Vector.tabulate(2)(out => inputs(if (controls.testBit(out)) 1 else 0))
    else {
      val half = width / 2
      val childBits = controlWidth(half)
      val childMask = (BigInt(1) << childBits) - 1
      val upperInputs = Vector.tabulate(half)(pair => inputs(2 * pair +
        (if (controls.testBit(2 * pair)) 1 else 0)))
      val lowerInputs = Vector.tabulate(half)(pair => inputs(2 * pair +
        (if (controls.testBit(2 * pair + 1)) 1 else 0)))
      val upper = evaluate(upperInputs, (controls >> width) & childMask)
      val lower = evaluate(lowerInputs, (controls >> (width + childBits)) & childMask)
      Vector.tabulate(width)(out =>
        if (controls.testBit(width + 2 * childBits + out)) lower(out / 2) else upper(out / 2))
    }
  }

  def solve(mapping: Vector[Int], maxSearchNodes: Long = 1000000L): Option[BigInt] = {
    controlWidth(mapping.size)
    require(mapping.forall(source => source >= -1 && source < mapping.size))
    require(maxSearchNodes > 0)
    val memo = mutable.Map.empty[Vector[Int], Option[BigInt]]
    var visited = 0L
    def broadcast(n: Int, source: Int): BigInt = {
      if (n == 2) if (source == 1) BigInt(3) else BigInt(0)
      else {
        val first = if ((source & 1) != 0) BigInt(1) << (2 * (source / 2)) else BigInt(0)
        first | (broadcast(n / 2, source / 2) << n)
      }
    }
    def search(route: Vector[Int]): Option[BigInt] = memo.getOrElseUpdate(route, {
      visited += 1
      require(visited <= maxSearchNodes, "external Benes search budget exhausted; split batch or retry offline")
      val n = route.size
      if (n == 2) Some(route.indices.foldLeft(BigInt(0)) { (bits, out) =>
        if (route(out) == 1) bits.setBit(out) else bits
      })
      else if (route.forall(_ < 0)) Some(BigInt(0))
      else if (route.filter(_ >= 0).distinct.size == 1)
        Some(broadcast(n, route.find(_ >= 0).get))
      else {
        // Vertices are OUTPUT occurrences, so copies of the same source may
        // enter different subnets. Coloring source IDs instead is incomplete.
        val adjacency = Array.fill(n)(mutable.ArrayBuffer.empty[Int])
        for (a <- route.indices if route(a) >= 0; b <- a + 1 until n if route(b) >= 0) {
          val outputConflict = (a ^ 1) == b && route(a) != route(b)
          val inputConflict = (route(a) >> 1) == (route(b) >> 1) && route(a) != route(b)
          if (outputConflict || inputConflict) { adjacency(a) += b; adjacency(b) += a }
        }
        val colors = Array.fill(n)(-1)
        val components = mutable.ArrayBuffer.empty[Vector[Int]]
        var legal = true
        for (seed <- route.indices if route(seed) >= 0 && colors(seed) < 0) {
          val queue = mutable.Queue(seed)
          val members = mutable.ArrayBuffer.empty[Int]
          colors(seed) = 0
          while (queue.nonEmpty) {
            val v = queue.dequeue()
            members += v
            for (next <- adjacency(v)) {
              if (colors(next) < 0) { colors(next) = colors(v) ^ 1; queue.enqueue(next) }
              else if (colors(next) == colors(v)) legal = false
            }
          }
          components += members.toVector
        }
        if (!legal) None
        else {
          // Complementing ALL components only exchanges the two child nets.
          val orientations = BigInt(1) << scala.math.max(0, components.size - 1)
          var flip = BigInt(0)
          var result: Option[BigInt] = None
          while (flip < orientations && result.isEmpty) {
            visited += 1
            require(visited <= maxSearchNodes, "external Benes search budget exhausted; split batch or retry offline")
            val actual = colors.clone()
            for (c <- 1 until components.size if flip.testBit(c - 1); v <- components(c)) actual(v) ^= 1
            val children = Array.fill(2, n / 2)(-1)
            var first = BigInt(0)
            var last = BigInt(0)
            for (out <- route.indices if route(out) >= 0) {
              val source = route(out)
              val color = actual(out)
              if ((source & 1) != 0) first = first.setBit(2 * (source / 2) + color)
              if (color != 0) last = last.setBit(out)
              children(color)(out / 2) = source / 2
            }
            for (upper <- search(children(0).toVector); lower <- search(children(1).toVector)) {
              val childBits = controlWidth(n / 2)
              result = Some(first | (upper << n) | (lower << (n + childBits)) |
                (last << (n + 2 * childBits)))
            }
            flip += 1
          }
          result
        }
      }
    })
    val result = search(mapping)
    result.foreach { controls =>
      val actual = evaluate(mapping.indices.toVector, controls)
      require(mapping.indices.forall(out => mapping(out) < 0 || actual(out) == mapping(out)),
        "external control verification failed")
    }
    result
  }

  /** Reproduce the PL's pair-major MFIU routes and source compaction/spreading.
    * Pass zero for an invalid fiber. Values themselves do not affect routing.
    */
  def mfiuMappings(cfg: TrapezoidConfig, aMasks: Vector[BigInt],
      bMasks: Vector[BigInt]): Option[(Vector[Int], Vector[Int])] = {
    require(cfg.macLanes == cfg.distributionWidth)
    require(aMasks.size == cfg.maxFibers && bMasks.size == cfg.maxFibers)
    require((aMasks ++ bMasks).forall(mask => mask >= 0 && mask.bitLength <= cfg.fiberWidth))
    val aUnion = aMasks.reduce(_ | _)
    val bUnion = bMasks.reduce(_ | _)
    def sources(masks: Vector[BigInt], other: BigInt): Map[(Int, Int), Int] = {
      val entries = for (fiber <- masks.indices; k <- 0 until cfg.fiberWidth
        if (masks(fiber) & other).testBit(k)) yield (fiber, k)
      entries.zipWithIndex.toMap
    }
    def spread(index: Int): Int = {
      if (cfg.macLaneIndexWidth == 7)
        (index & 7) | (((index >> 5) & 3) << 3) | (((index >> 3) & 3) << 5)
      else ((index << 1) & (cfg.macLanes - 1)) | (index >> (cfg.macLaneIndexWidth - 1))
    }
    val as = sources(aMasks, bUnion)
    val bs = sources(bMasks, aUnion)
    val routes = (for (a <- aMasks.indices; b <- bMasks.indices; k <- 0 until cfg.fiberWidth
      if (aMasks(a) & bMasks(b)).testBit(k)) yield (spread(as((a, k))), spread(bs((b, k))))).toVector
    if (routes.size > cfg.macLanes) None
    else Some((routes.map(_._1).padTo(cfg.macLanes, -1), routes.map(_._2).padTo(cfg.macLanes, -1)))
  }

  /** None requests batch splitting; it must never be converted to zero controls. */
  def prepare(cfg: TrapezoidConfig, aMasks: Vector[BigInt],
      bMasks: Vector[BigInt]): Option[Controls] = for {
    mappings <- mfiuMappings(cfg, aMasks, bMasks)
    a <- solve(mappings._1)
    b <- solve(mappings._2)
  } yield Controls(a, b)
}
