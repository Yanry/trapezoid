package trapezoid

import spinal.core._
import spinal.core.sim._
import java.nio.charset.StandardCharsets
import java.nio.file.{Files, Paths}
import scala.collection.mutable
import scala.util.Random
import scala.sys.process.Process

/** External software scheduling of real RTL; contains no synthesizable mapper.
  * Timed phases are deliberately serialized and are not a system benchmark.
  */
object DatapathReplayCycleSimulation extends App {
  val options = args.map { argument =>
    val parts = argument.stripPrefix("--").split("=", 2)
    require(parts.length == 2, s"expected --name=value: $argument")
    parts(0) -> parts(1)
  }.toMap
  require(options.keySet.subsetOf(Set("scale", "distribution", "dsp", "measurements", "programmable-mrn")))
  val scale = options.getOrElse("scale", "small")
  require(Set("small", "medium").contains(scale), "replay supports small or medium")
  // Fedora installs the executable outside VERILATOR_ROOT. Hierarchical
  // Verilation launches it recursively; use the same compatibility layout as
  // the paper simulations, without changing the system installation.
  if (scale == "medium" && !sys.env.contains("TRAPEZOID_MEDIUM_REPLAY_WORKER") &&
      Files.exists(Paths.get("/usr/bin/verilator_bin")) &&
      Files.exists(Paths.get("/usr/share/verilator/include"))) {
    val root = Paths.get("simWorkspace", "verilator-root").toAbsolutePath.normalize()
    val bin = root.resolve("bin")
    Files.createDirectories(bin)
    def ensureLink(link: java.nio.file.Path, target: java.nio.file.Path): Unit =
      if (!Files.exists(link)) Files.createSymbolicLink(link, target)
    ensureLink(root.resolve("include"), Paths.get("/usr/share/verilator/include"))
    ensureLink(bin.resolve("verilator_bin"), Paths.get("/usr/bin/verilator_bin"))
    for (tool <- Seq("verilator_includer", "verilator_ccache_report", "verilator_difftree"))
      ensureLink(bin.resolve(tool), Paths.get("/usr/share/verilator/bin", tool))
    val status = Process(Seq(
      Paths.get(System.getProperty("java.home"), "bin", "java").toString,
      "-Xmx16G", "-cp", System.getProperty("java.class.path"),
      "trapezoid.DatapathReplayCycleSimulation") ++ args, None,
      "TRAPEZOID_MEDIUM_REPLAY_WORKER" -> "1", "VERILATOR_ROOT" -> root.toString).!
    sys.exit(status)
  }
  val distribution = options.getOrElse("distribution", if (scale == "medium") "crossbar" else "benes")
  val dsp = options.getOrElse("dsp", "true")
  require(Set("true", "false").contains(dsp))
  val base = TrapezoidDatapathConfig.forDistribution(scale, dsp.toBoolean, distribution)
  val programmableMrn = options.getOrElse("programmable-mrn", base.core.programmableMrn.toString)
  require(Set("true", "false").contains(programmableMrn))
  val config = base.copy(core = base.core.copy(programmableMrn = programmableMrn.toBoolean))
  val cfg = config.core
  val cacheCfg = config.clusters.cache
  val dimension = 16
  val categories = Vector(("HSxHS", 0.005, 0.005), ("HSxMS", 0.005, 0.25),
    ("HSxD", 0.005, 1.0), ("MSxMS", 0.25, 0.25),
    ("MSxD", 0.25, 1.0), ("DxD", 1.0, 1.0))
  val records = mutable.ArrayBuffer.empty[String]
  val simConfig = SimConfig.withVerilator
    .addSimulatorFlag("-CFLAGS -std=c++14")
    .addSimulatorFlag("-LDFLAGS -std=c++14")

  val compiled = if (scale == "medium") {
    // Compile the identical RTL with each repeated PE as a Verilator block.
    // Flattening sixteen 128-lane crossbars at once exceeds workstation RAM.
    val suffix = if (cfg.externalBenesControl) "-external-benes" else ""
    val directory = Paths.get("simWorkspace", s"medium-datapath-rtl$suffix").toAbsolutePath
    Files.createDirectories(directory)
    val report = SpinalConfig(targetDirectory = directory.toString,
      oneFilePerComponent = false).generateVerilog(new TrapezoidDatapath(config))
    val path = directory.resolve("TrapezoidDatapath.v")
    val rtl = new String(Files.readAllBytes(path), StandardCharsets.UTF_8)
    val declaration = rtl.indexOf("module TrapezoidPERow (")
    require(declaration >= 0)
    val headerEnd = rtl.indexOf(");", declaration) + 2
    Files.write(path, (rtl.take(headerEnd) + "\n  /*verilator hier_block*/" +
      rtl.drop(headerEnd)).getBytes(StandardCharsets.UTF_8))
    simConfig.addSimulatorFlag("--hierarchical")
      .addSimulatorFlag("--verilate-jobs 1")
      .addSimulatorFlag("--build-dep-bin /usr/bin/verilator_bin")
      .addSimulatorFlag("--output-split 20000")
      .addSimulatorFlag("--output-split-cfuncs 20000")
      .compile(report)
  } else simConfig.compile(new TrapezoidDatapath(config))
  compiled.doSim { dut =>
    val modes = Vector(TrapezoidDataflow.DenseIp, TrapezoidDataflow.TrIp,
      TrapezoidDataflow.TrGt, TrapezoidDataflow.TrGs)
    dut.clockDomain.forkStimulus(10)
    var cycle = 0L
    val random = new Random(0xDA7A)
    def zero(data: Data): Unit = data.flatten.foreach {
      case value: Bool => value #= false
      case value: UInt => value #= 0
      case value: SInt => value #= 0
      case value: Bits => value #= 0
      case _: SpinalEnumCraft[_] => () // Enum values are set at each command/request.
    }
    for (row <- 0 until cfg.peRows) {
      dut.io.commands(row).valid #= false
      zero(dut.io.commands(row).payload)
      dut.io.commands(row).payload.mode #= TrapezoidDataflow.DenseIp
      dut.io.responses(row).ready #= false
      dut.io.mrnProgram(row).valid #= false
      zero(dut.io.mrnProgram(row).payload)
      dut.io.mrnProgram(row).payload.profile #= SpatialMrnProfile.IpReduction
      dut.io.mrnProgram(row).payload.mode #= SpatialMrnNodeMode.IpReduce
      for (bank <- 0 until cfg.localBanks) {
        dut.io.temporalMrnInputs(row)(bank).valid #= false
        zero(dut.io.temporalMrnInputs(row)(bank).payload)
        dut.io.temporalMrnInputs(row)(bank).payload.mode #= MrnNodeMode.GustavsonMerge
        dut.io.temporalMrnOutputs(row)(bank).ready #= false
        dut.io.localBuffers(row).writes(bank).valid #= false
        zero(dut.io.localBuffers(row).writes(bank).payload)
        dut.io.localBuffers(row).readCommands(bank).valid #= false
        dut.io.localBuffers(row).readCommands(bank).payload #= 0
      }
    }
    for (client <- 0 until cacheCfg.clientCount) {
      dut.io.cacheRequests(client).valid #= false
      zero(dut.io.cacheRequests(client).payload)
      dut.io.cacheResponses(client).ready #= false
    }
    for (channel <- 0 until cacheCfg.refillChannelCount) {
      dut.io.refillRequests(channel).ready #= false
      dut.io.refillResponses(channel).valid #= false
      zero(dut.io.refillResponses(channel).payload)
    }
    dut.io.cacheClear #= false
    dut.clockDomain.waitSampling(10)

    case class Refill(address: Int, bank: Int, due: Long)
    val pending = mutable.ArrayBuffer.empty[Refill]
    val held = Array.fill[Option[Refill]](cacheCfg.refillChannelCount)(None)
    var image = Vector.empty[BigInt]
    var refillTransfers = 0
    def step(observe: => Unit = ()): Unit = {
      require(cycle < 2000000, "replay timeout")
      for (channel <- 0 until cacheCfg.refillChannelCount) {
        dut.io.refillRequests(channel).ready #= (cycle % 11 != 0)
        if (held(channel).isEmpty) {
          val index = pending.lastIndexWhere(_.due <= cycle)
          if (index >= 0) held(channel) = Some(pending.remove(index))
        }
        val response = dut.io.refillResponses(channel)
        response.valid #= held(channel).nonEmpty
        held(channel).foreach { request =>
          response.payload.address #= request.address
          response.payload.bank #= request.bank
          response.payload.data #= image(request.address)
          response.payload.error #= false
        }
      }
      sleep(1)
      observe
      for (channel <- 0 until cacheCfg.refillChannelCount) {
        val request = dut.io.refillRequests(channel)
        if (request.valid.toBoolean && request.ready.toBoolean) {
          pending += Refill(request.payload.address.toInt, request.payload.bank.toInt,
            cycle + 5 + (request.payload.address.toInt % 3) * 3)
        }
        val response = dut.io.refillResponses(channel)
        if (response.valid.toBoolean && response.ready.toBoolean) {
          held(channel) = None
          refillTransfers += 1
        }
      }
      dut.clockDomain.waitSampling()
      cycle += 1
      sleep(1)
    }
    def signed(value: BigInt, width: Int): BigInt =
      if (value.testBit(width - 1)) value - (BigInt(1) << width) else value

    for (((category, densityA, densityB), categoryIndex) <- categories.zipWithIndex) {
      def matrix(density: Double, seed: Int): Vector[Vector[Int]] = {
        val rng = new Random(seed)
        val nnz = scala.math.max(1, (dimension * dimension * density).toInt)
        // Keep (0,0) active so HS categories exercise a real multiplication.
        val active = (Vector(0) ++ rng.shuffle((1 until dimension * dimension).toVector)
          .take(nnz - 1)).toSet
        Vector.tabulate(dimension, dimension) { (row, column) =>
          if (active(row * dimension + column)) {
            val magnitude = rng.nextInt(3) + 1
            if (rng.nextBoolean()) magnitude else -magnitude
          } else 0
        }
      }
      val originalA = matrix(densityA, 9700 + categoryIndex)
      val originalB = matrix(densityB, 9800 + categoryIndex)
      val golden = Vector.tabulate(dimension, dimension) { (row, column) =>
        (0 until dimension).map(k => originalA(row)(k) * originalB(k)(column)).sum
      }
      for (mode <- modes) {
        val started = cycle
        dut.io.cacheClear #= true
        step()
        dut.io.cacheClear #= false
        assert(pending.isEmpty && held.forall(_.isEmpty))
        val bytes = originalA.flatten ++ originalB.flatten
        image = bytes.grouped(cacheCfg.lineWidth / 8).map { values =>
          values.zipWithIndex.foldLeft(BigInt(0)) { case (bits, (value, index)) =>
            bits | (BigInt(value & 255) << (index * 8))
          }
        }.toVector
        val fetched = Array.fill[BigInt](image.size)(0)
        val requestCounts = Array.fill(cacheCfg.clientCount)(0)
        val queues = Array.fill(cacheCfg.clientCount)(mutable.Queue.empty[Int])
        var received = 0
        val cacheStart = cycle
        val refillStart = refillTransfers
        // Cold and warm passes through every cache client and both refill channels.
        for (pass <- 0 until 2) {
          val assignments = (0 until image.size).groupBy(_ % cacheCfg.clientCount)
          val next = Array.fill(cacheCfg.clientCount)(0)
          val target = received + image.size
          while (received < target) {
            for (client <- 0 until cacheCfg.clientCount) {
              val addresses = assignments.getOrElse(client, Vector.empty[Int])
              val valid = next(client) < addresses.size
              val request = dut.io.cacheRequests(client)
              request.valid #= valid
              if (valid) {
                request.payload.address #= addresses(next(client))
                request.payload.requestId #= requestCounts(client)
              }
              dut.io.cacheResponses(client).ready #= (cycle % 9 >= 3)
            }
            step {
              for (client <- 0 until cacheCfg.clientCount) {
                val request = dut.io.cacheRequests(client)
                if (request.valid.toBoolean && request.ready.toBoolean) {
                  queues(client).enqueue(request.payload.address.toInt)
                  next(client) += 1
                  requestCounts(client) += 1
                }
                val response = dut.io.cacheResponses(client)
                if (response.valid.toBoolean && response.ready.toBoolean) {
                  val address = queues(client).dequeue()
                  assert(!response.payload.error.toBoolean)
                  assert(response.payload.data.toBigInt == image(address))
                  fetched(address) = response.payload.data.toBigInt
                  received += 1
                }
              }
            }
          }
        }
        for (client <- 0 until cacheCfg.clientCount) {
          dut.io.cacheRequests(client).valid #= false
          dut.io.cacheResponses(client).ready #= false
        }
        val cacheCycles = cycle - cacheStart
        assert(pending.isEmpty && held.forall(_.isEmpty))
        assert(queues.forall(_.isEmpty))
        assert(dut.io.cacheMisses.toLong == image.size)
        assert(dut.io.cacheHits.toLong == image.size)
        val cachedBytes = fetched.toVector.flatMap(line =>
          (0 until cacheCfg.lineWidth / 8).map(index => signed((line >> (8 * index)) & 255, 8).toInt))
        val a = cachedBytes.take(dimension * dimension).grouped(dimension).map(_.toVector).toVector
        val b = cachedBytes.drop(dimension * dimension).grouped(dimension).map(_.toVector).toVector

        case class Task(aRows: Vector[Int], bColumns: Vector[Int], base: Int,
            gustRow: Int = -1, gustK: Int = 0, columns: Vector[Int] = Vector.empty,
            controls: Option[ExternalBenesSchedule.Controls] = None)
        val tasks = mutable.ArrayBuffer.empty[Task]
        def prepare(rows: Vector[Int], columns: Vector[Int], base: Int): Option[ExternalBenesSchedule.Controls] = {
          def mask(values: Seq[Int]): BigInt = values.zipWithIndex.foldLeft(BigInt(0)) {
            case (bits, (value, k)) => if (value != 0) bits.setBit(k) else bits
          }
          val aMasks = rows.map(row => mask((0 until cfg.fiberWidth)
            .map(k => if (base + k < dimension) a(row)(base + k) else 0)))
          val bMasks = columns.map(column => mask((0 until cfg.fiberWidth)
            .map(k => if (base + k < dimension) b(base + k)(column) else 0)))
          ExternalBenesSchedule.prepare(cfg, aMasks.padTo(cfg.maxFibers, BigInt(0)),
            bMasks.padTo(cfg.maxFibers, BigInt(0)))
        }
        if (mode == TrapezoidDataflow.DenseIp) {
          for (row <- 0 until dimension; column <- 0 until dimension;
               base <- 0 until dimension by cfg.fiberWidth)
            tasks += Task(Vector(row), Vector(column), base)
        } else if (mode == TrapezoidDataflow.TrIp) {
          for (base <- 0 until dimension by cfg.fiberWidth;
               row <- 0 until dimension by 2; column <- 0 until dimension by 2) {
            val pairs = for (r <- row until row + 2; c <- column until column + 2) yield (r, c)
            val count = pairs.map { case (r, c) =>
              (base until scala.math.min(dimension, base + cfg.fiberWidth))
                .count(k => a(r)(k) != 0 && b(k)(c) != 0)
            }.sum
            val controls = if (cfg.externalBenesControl && count <= cfg.macLanes)
              prepare(Vector(row, row + 1), Vector(column, column + 1), base) else None
            if (count <= cfg.macLanes && (!cfg.externalBenesControl || controls.isDefined))
              tasks += Task(Vector(row, row + 1), Vector(column, column + 1), base, controls = controls)
            else pairs.foreach { case (r, c) =>
              val single = if (cfg.externalBenesControl) prepare(Vector(r), Vector(c), base) else None
              require(!cfg.externalBenesControl || single.isDefined, "single-fiber fallback must route")
              tasks += Task(Vector(r), Vector(c), base, controls = single)
            }
          }
        } else {
          for (row <- 0 until dimension; k <- 0 until dimension if a(row)(k) != 0) {
            val columns = (0 until dimension).filter(column => b(k)(column) != 0).toVector
            columns.grouped(cfg.cacheLineWords).foreach(group =>
              tasks += Task(Vector.empty, Vector.empty, 0, row, k, group.toVector))
          }
        }
        val perRow = Vector.tabulate(cfg.peRows)(row => tasks.zipWithIndex.collect {
          case (task, index) if index % cfg.peRows == row => task
        }.toVector)
        def drive(row: Int, task: Task, tag: Int, last: Boolean): Unit = {
          val command = dut.io.commands(row).payload
          zero(command)
          command.mode #= mode
          command.responseTag #= tag
          command.endOfTile #= last
          if (cfg.externalBenesControl) {
            // DenseIp full masks bypass the fabric, Gustavson ignores controls.
            command.trip.aControls #= task.controls.map(_.a).getOrElse(BigInt(0))
            command.trip.bControls #= task.controls.map(_.b).getOrElse(BigInt(0))
          }
          if (mode == TrapezoidDataflow.DenseIp || mode == TrapezoidDataflow.TrIp) {
            for ((matrixRow, index) <- task.aRows.zipWithIndex) {
              val values = (task.base until task.base + cfg.fiberWidth)
                .map(k => if (k < dimension) a(matrixRow)(k) else 0)
              val mask = values.zipWithIndex.filter { case (v, _) => v != 0 || mode == TrapezoidDataflow.DenseIp }
                .foldLeft(BigInt(0)) { case (bits, (_, coordinate)) => bits.setBit(coordinate) }
              command.trip.a(index).valid #= true
              command.trip.a(index).tag #= matrixRow
              command.trip.a(index).mask #= mask
              val packed = values.zipWithIndex.filter { case (_, coordinate) => mask.testBit(coordinate) }.map(_._1)
              for ((value, offset) <- packed.zipWithIndex) command.trip.a(index).values(offset) #= value
            }
            for ((matrixColumn, index) <- task.bColumns.zipWithIndex) {
              val values = (task.base until task.base + cfg.fiberWidth)
                .map(k => if (k < dimension) b(k)(matrixColumn) else 0)
              val mask = values.zipWithIndex.filter { case (v, _) => v != 0 || mode == TrapezoidDataflow.DenseIp }
                .foldLeft(BigInt(0)) { case (bits, (_, coordinate)) => bits.setBit(coordinate) }
              command.trip.b(index).valid #= true
              command.trip.b(index).tag #= matrixColumn
              command.trip.b(index).mask #= mask
              val packed = values.zipWithIndex.filter { case (_, coordinate) => mask.testBit(coordinate) }.map(_._1)
              for ((value, offset) <- packed.zipWithIndex) command.trip.b(index).values(offset) #= value
            }
          } else {
            for ((column, lane) <- task.columns.zipWithIndex) {
              val source = if (mode == TrapezoidDataflow.TrGt) lane * cfg.macLanesPerSubrow else 0
              command.gustavson.a(source).valid #= true
              command.gustavson.a(source).row #= task.gustRow
              command.gustavson.a(source).k #= task.gustK
              command.gustavson.a(source).value #= a(task.gustRow)(task.gustK)
              command.gustavson.b(lane).valid #= true
              command.gustavson.b(lane).aIndex #= source
              command.gustavson.b(lane).k #= task.gustK
              command.gustavson.b(lane).column #= column
              command.gustavson.b(lane).value #= b(task.gustK)(column)
            }
          }
        }
        case class Product(row: Int, column: Int, value: BigInt)
        val products = Array.fill(cfg.peRows)(mutable.ArrayBuffer.empty[Product])
        val sent = Array.fill(cfg.peRows)(0)
        val returned = Array.fill(cfg.peRows)(0)
        val acceptedTags = Array.fill(cfg.peRows)(mutable.Queue.empty[Int])
        var firstAccept = -1L
        var finalResponse = -1L
        val peStart = cycle
        while (returned.sum < tasks.size) {
          for (row <- 0 until cfg.peRows) {
            val valid = sent(row) < perRow(row).size
            dut.io.commands(row).valid #= valid
            if (valid) drive(row, perRow(row)(sent(row)), sent(row) % (1 << cfg.responseTagWidth),
              sent(row) == perRow(row).size - 1)
            dut.io.responses(row).ready #= (cycle % 13 >= 5)
          }
          step {
            for (row <- 0 until cfg.peRows) {
              if (dut.io.commands(row).valid.toBoolean && dut.io.commands(row).ready.toBoolean) {
                if (firstAccept < 0) firstAccept = cycle
                acceptedTags(row).enqueue(sent(row) % (1 << cfg.responseTagWidth))
                sent(row) += 1
              }
              val response = dut.io.responses(row)
              if (response.valid.toBoolean && response.ready.toBoolean) {
                assert(!response.payload.overflow.toBoolean, s"$category/$mode PE overflow")
                assert(response.payload.mode.toEnum == mode)
                assert(response.payload.responseTag.toInt == acceptedTags(row).dequeue())
                assert(response.payload.results(0).endOfTile.toBoolean ==
                  (returned(row) == perRow(row).size - 1))
                for (index <- 0 until response.payload.count.toInt) {
                  val result = response.payload.results(index)
                  assert(result.valid.toBoolean)
                  products(row) += Product(result.row.toInt, result.column.toInt, result.value.toBigInt)
                }
                returned(row) += 1
                finalResponse = cycle
              }
            }
          }
        }
        for (row <- 0 until cfg.peRows) {
          dut.io.commands(row).valid #= false
          dut.io.responses(row).ready #= false
        }
        val pePhaseCycles = cycle - peStart
        val peWindowCycles = if (tasks.isEmpty) 0L else finalResponse - firstAccept + 1

        // Host submits each product to the exported temporal node. There is
        // no Gustavson accumulator/scheduler hidden in the synthesized top.
        val partials = Array.fill(cfg.peRows)(mutable.Map.empty[(Int, Int), BigInt])
        val temporalStart = cycle
        for (index <- 0 until products.map(_.size).max) {
          val waiting = mutable.Set.empty[Int]
          val accepted = mutable.Set.empty[Int]
          for (row <- 0 until cfg.peRows if index < products(row).size) {
            waiting += row
            val product = products(row)(index)
            val bank = product.column % cfg.localBanks
            val request = dut.io.temporalMrnInputs(row)(bank)
            val old = partials(row).getOrElse((product.row, product.column), BigInt(0))
            request.valid #= true
            request.payload.mode #= (if (mode == TrapezoidDataflow.DenseIp || mode == TrapezoidDataflow.TrIp)
              MrnNodeMode.IpReduce else MrnNodeMode.GustavsonMerge)
            for (entry <- Seq(request.payload.left, request.payload.right)) {
              entry.valid #= true
              entry.row #= product.row
              entry.column #= product.column
            }
            request.payload.left.value #= old
            request.payload.right.value #= product.value
          }
          while (waiting.nonEmpty) {
            for (row <- waiting; bank <- 0 until cfg.localBanks)
              dut.io.temporalMrnOutputs(row)(bank).ready #= (cycle % 7 >= 2)
            step {
              for (row <- waiting.toVector) {
                val product = products(row)(index)
                val bank = product.column % cfg.localBanks
                val request = dut.io.temporalMrnInputs(row)(bank)
                if (request.valid.toBoolean && request.ready.toBoolean) accepted += row
                val response = dut.io.temporalMrnOutputs(row)(bank)
                if (response.valid.toBoolean && response.ready.toBoolean) {
                  assert(accepted(row))
                  assert(response.payload.first.row.toInt == product.row)
                  assert(response.payload.first.column.toInt == product.column)
                  val key = (product.row, product.column)
                  val expected = partials(row).getOrElse(key, BigInt(0)) + product.value
                  assert(response.payload.first.value.toBigInt == expected)
                  assert(response.payload.consumeLeft.toBoolean && response.payload.consumeRight.toBoolean)
                  partials(row)(key) = expected
                  waiting -= row
                }
              }
            }
            for (row <- accepted) {
              val bank = products(row)(index).column % cfg.localBanks
              dut.io.temporalMrnInputs(row)(bank).valid #= false
            }
          }
          for (row <- 0 until cfg.peRows; bank <- 0 until cfg.localBanks)
            dut.io.temporalMrnOutputs(row)(bank).ready #= false
        }
        val temporalCycles = cycle - temporalStart
        for (row <- 0 until dimension; column <- 0 until dimension) {
          assert(partials.map(_.getOrElse((row, column), BigInt(0))).sum == golden(row)(column),
            s"$category/$mode C[$row,$column]")
        }
        // Write then read every line in every bank/PE. Store one dense 16x16
        // partial matrix per PE, using byte-masked writes with two passes.
        val bufferStart = cycle
        val lineMask = (BigInt(1) << cfg.localLineWidth) - 1
        val lowerByteMask = (BigInt(1) << (cfg.localLineBytes / 2)) - 1
        def line(row: Int, bank: Int, address: Int): BigInt =
          (0 until cfg.localWordsPerBank).foldLeft(BigInt(0)) { (bits, word) =>
            val element = (address * cfg.localBanks + bank) * cfg.localWordsPerBank + word
            val value = partials(row).getOrElse((element / dimension, element % dimension), BigInt(0))
            bits | ((value & ((BigInt(1) << cfg.accumulatorWidth) - 1)) << (word * cfg.accumulatorWidth))
          }
        val addresses = dimension * dimension / (cfg.localBanks * cfg.localWordsPerBank)
        for (address <- 0 until addresses; half <- 0 until 2) {
          for (row <- 0 until cfg.peRows; bank <- 0 until cfg.localBanks) {
            val write = dut.io.localBuffers(row).writes(bank)
            write.valid #= true
            write.payload.address #= address
            write.payload.data #= line(row, bank, address)
            write.payload.mask #= (if (half == 0) lowerByteMask
              else lowerByteMask << (cfg.localLineBytes / 2))
          }
          step()
        }
        for (row <- 0 until cfg.peRows; bank <- 0 until cfg.localBanks)
          dut.io.localBuffers(row).writes(bank).valid #= false
        for (address <- 0 until addresses + 1) {
          for (row <- 0 until cfg.peRows; bank <- 0 until cfg.localBanks) {
            val read = dut.io.localBuffers(row).readCommands(bank)
            read.valid #= (address < addresses)
            read.payload #= (address % addresses)
          }
          step {
            for (row <- 0 until cfg.peRows; bank <- 0 until cfg.localBanks) {
              val response = dut.io.localBuffers(row).readResponses(bank)
              assert(response.valid.toBoolean == (address > 0))
              if (address > 0) assert(response.payload.toBigInt == (line(row, bank, address - 1) & lineMask))
            }
          }
        }
        val bufferCycles = cycle - bufferStart
        val replayCycles = cycle - started
        records += Seq(category, mode.toString, distribution, dsp,
          tasks.size, cacheCycles, pePhaseCycles, peWindowCycles,
          temporalCycles, bufferCycles, replayCycles, refillTransfers - refillStart).mkString(",")
        println(s"$category/$mode: external replay=$replayCycles, PE window=$peWindowCycles, commands=${tasks.size}")
      }
    }
    assert(pending.isEmpty && held.forall(_.isEmpty))
  }
  val path = Paths.get(options.getOrElse("measurements",
    if (cfg.externalBenesControl) "target/datapath-replay-medium-external-benes.csv"
    else if (scale == "medium") "target/datapath-replay-medium.csv" else "target/datapath-replay.csv"))
    .toAbsolutePath.normalize()
  Files.createDirectories(path.getParent)
  val header = "category,mode,distribution,dspHint,commandCount,cacheCycles,pePhaseCycles,peWindowCycles,temporalCycles,bufferCycles,replayCycles,refillTransfers"
  Files.write(path, (header + "\n" + records.mkString("\n") + "\n").getBytes(StandardCharsets.UTF_8))
  println(s"PASS ${records.size} externally scheduled RTL workloads; measurements: $path")
}
