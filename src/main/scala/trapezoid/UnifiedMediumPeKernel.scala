package trapezoid

import spinal.core._
import java.nio.file.{Files, Path}

/** Elaborate one real PE definition, then instantiate it sixteen times.
  * This only bounds Scala elaboration memory; every RTL instance has its own
  * registers, FIFOs, solver and arithmetic. Prefix avoids helper-module name
  * collisions with the separately elaborated scheduler/cache hierarchy.
  */
object UnifiedMediumPeKernel {
  val definition = "MediumKernel_TrapezoidPERow"

  def generate(cfg: TrapezoidConfig, directory: Path): Path = {
    Files.createDirectories(directory)
    SpinalConfig(targetDirectory = directory.toString,
      globalPrefix = "MediumKernel_", oneFilePerComponent = false)
      .generateVerilog(new TrapezoidPERow(cfg))
    directory.resolve(s"$definition.v")
  }
}

class UnifiedMediumPeKernel(cfg: TrapezoidConfig, source: Path)
    extends BlackBox with TrapezoidPERowComponent {
  val io = TrapezoidPERowIo(cfg)
  val clk = in Bool()
  val reset = in Bool()
  setBlackBoxName(UnifiedMediumPeKernel.definition)
  mapCurrentClockDomain(clock = clk, reset = reset)
  addRTLPath(source.toString)
  addRTLPath("src/main/resources/rtl/TrapezoidBenesRouteControl.sv")
}
