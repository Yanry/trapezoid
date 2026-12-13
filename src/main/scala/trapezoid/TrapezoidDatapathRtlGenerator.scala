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
  require(options.keySet.subsetOf(Set("scale", "dsp", "distribution", "output")))
  val scale = options.getOrElse("scale", "small")
  val dsp = options.getOrElse("dsp", "true")
  val distribution = options.getOrElse("distribution", if (scale == "medium") "crossbar" else "benes")
  require(Set("true", "false").contains(dsp))
  require(Set("benes", "crossbar").contains(distribution))
  val config = TrapezoidDatapathConfig(scale, dsp.toBoolean, distribution == "benes")
  val output = Paths.get(options.getOrElse("output", s"generated-datapath-$scale"))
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
}
