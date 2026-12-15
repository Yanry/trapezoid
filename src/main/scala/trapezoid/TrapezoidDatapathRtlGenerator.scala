package trapezoid

import spinal.core._
import java.nio.file.{Files, Paths, StandardCopyOption}

/** Complete PE boundary, including MFIU and Beneš solver/fabric when selected. */
object GenerateTrapezoidDatapath extends App {
  val options = args.map { argument =>
    val parts = argument.stripPrefix("--").split("=", 2)
    require(parts.length == 2, s"expected --name=value: $argument")
    parts(0) -> parts(1)
  }.toMap
  require(options.keySet.subsetOf(Set("scale", "dsp", "distribution", "output", "programmable-mrn")))
  val scale = options.getOrElse("scale", "small")
  val dsp = options.getOrElse("dsp", "true")
  val distribution = options.getOrElse("distribution", if (scale == "medium") "crossbar" else "benes")
  require(Set("true", "false").contains(dsp))
  val base = TrapezoidDatapathConfig.forDistribution(scale, dsp.toBoolean, distribution)
  val programmableMrn = options.getOrElse("programmable-mrn", base.core.programmableMrn.toString)
  require(Set("true", "false").contains(programmableMrn))
  val config = base.copy(core = base.core.copy(programmableMrn = programmableMrn.toBoolean))
  val suffix = if (distribution == "external-benes") "-external-benes" else ""
  val output = Paths.get(options.getOrElse("output", s"generated-datapath-$scale$suffix"))
    .toAbsolutePath.normalize()
  Files.createDirectories(output)
  SpinalConfig(mode = Verilog, targetDirectory = output.toString,
    oneFilePerComponent = false).generate(new TrapezoidDatapath(config))
  for (name <- Seq("TrapezoidSram.v", "TrapezoidBenesRouteControl.sv")) {
    Files.copy(Paths.get("src/main/resources/rtl", name), output.resolve(name),
      StandardCopyOption.REPLACE_EXISTING)
  }
  println(s"TrapezoidDatapath: ${config.core.peRows} rows x ${config.core.macLanes} MAC, " +
    s"$distribution, DSP hint=$dsp, ${config.clusters.clusterCount} cache clusters")
  println(s"RTL: $output; scheduling/refill service are external")
  println(s"MRN control: ${if (config.core.programmableMrn) "programmable" else "static default policies; programming writes ignored"}")
  println(s"Multiplier hints per row: DSP=${if (dsp.toBoolean) config.core.macLanes - config.core.lutMultipliersPerRow else 0}, " +
    s"forced LUT=${config.core.lutMultipliersPerRow}; physical utilization requires synthesis")
}
