# UnifiedEndToEndSystem DC synthesis

These scripts synthesize the generated `UnifiedEndToEndSystem.v` top, not the
old standalone multiplier design.

`pre_dc.tcl` explicitly sources `synopsys_dc.setup` before `analyze` and
`elaborate`. Override it when using another technology setup:

```bash
DC_SETUP_FILE=/path/to/.synopsys_dc.setup \
  scripts/scripts_trapezoid/run_dc.sh
```

## Generate one shared four-mode RTL top

Small:

```bash
sbt -batch 'Compile/runMain trapezoid.GenerateUnifiedEndToEndSystem --scale=small'
```

On branch `optimize/crossbar-distribution` this defaults to direct A/B
multicast crossbars. It does not instantiate Beneš solvers, control caches or
fabrics. Generate a separate Beneš reference for area/cycle comparison with:

```bash
sbt -batch 'Compile/runMain trapezoid.GenerateUnifiedEndToEndSystem --scale=small --distribution=benes --output=target/crossbar-benes-reference'
```

The generator still copies the unused Beneš dependency file for compatibility
with existing synthesis file lists; the default top does not reference it.

Scaled paper or full paper:

```bash
sbt -batch 'Compile/runMain trapezoid.GenerateUnifiedEndToEndSystem --scale=scaled-paper'
sbt -batch 'Compile/runMain trapezoid.GenerateUnifiedEndToEndSystem --scale=paper'
```

These commands generate one `UnifiedEndToEndSystem` containing DenseIp,
TrIp, TrGT, and TrGS. `ModeSharedTileController` arbitrates the modes onto one
physical PE-row array and shared local storage. The output directories are
`generated-unified-small`, `generated-unified-scaled-paper`, and
`generated-unified-paper`.

## Generate RTL through the RTL simulation flow

Small end-to-end RTL:

```bash
sbt -batch 'Test/runMain trapezoid.EndToEndCycleSimulation --scale=small --mode=TrIp --category=HSxHS --samples=1'
```

Paper end-to-end RTL for one specialized mode:

```bash
sbt -batch 'Test/runMain trapezoid.EndToEndCycleSimulation --scale=paper --mode=TrIp --category=HSxHS --samples=1'
```

The paper command is expensive. It creates the generated top under a
`simWorkspace/unified-profile-*` directory.

## Run synthesis

The separately generated externally scheduled datapath is also supported:

```bash
sbt -batch 'Compile/runMain trapezoid.GenerateTrapezoidDatapath --scale=small'
TOP_NAME=TrapezoidDatapath SYNTH_PROFILE=small CLOCK_PERIOD_NS=2.0 \
  scripts/scripts_trapezoid/run_dc.sh
```

This defaults to DSP hints and complete Beneš PE rows. The source is
`generated-datapath-small/TrapezoidDatapath.v`, and reports go to
`dc_output_datapath/small_dc_output`. Compare against a separately generated
`UnifiedEndToEndSystem --dsp=true --distribution=benes` under the same constraints.
The datapath has no matrix descriptor frontend, task scheduler or C writeback;
cache arbitration, MSHRs, PE route control and local buffer ports are retained.

The medium datapath has 16 PE rows x 128 INT8 MAC lanes, 128-coordinate fibers,
and defaults to Crossbar + DSP hints. Buffer sizing per row, cache dimensions,
and command/route FIFO depth/latency match the generated small datapath:

```bash
sbt -batch 'Compile/runMain trapezoid.GenerateTrapezoidDatapath --scale=medium'
TOP_NAME=TrapezoidDatapath SYNTH_PROFILE=medium \
  scripts/scripts_trapezoid/run_dc.sh
```

RTL is under `generated-datapath-medium`, reports under
`dc_output_datapath/medium_dc_output`. The datapath profile uses an external scheduler. The separate Unified medium
profile restores scheduling for 16x128 INT8 MACs, maxFibers=4 and a
1 MiB/512-bit/26-client cache. Generate and synthesize it with the following commands.

```bash
sbt -batch 'set Compile / run / javaOptions := Seq("-Xmx24G", "-XX:+UseG1GC")' 'Compile/runMain trapezoid.GenerateUnifiedEndToEndSystem --scale=medium --distribution=benes --dsp=true'
TOP_NAME=UnifiedEndToEndSystem SYNTH_PROFILE=medium scripts/scripts_trapezoid/run_dc.sh
```

Unified RTL is under `generated-unified-medium`; it still needs platform AXI,
DDR and PCIe integration. See section 9.10 for heap requirements and validation.

For the medium external-control Beneš variant (120 DSP-hinted + 8 forced-LUT
INT8 products per row), generate into its separate directory and explicitly
select that RTL for synthesis:

```bash
sbt -batch 'Compile/runMain trapezoid.GenerateTrapezoidDatapath --scale=medium --distribution=external-benes --dsp=true'
TOP_NAME=TrapezoidDatapath SYNTH_PROFILE=medium \
  RTL_FILE="$PWD/generated-datapath-medium-external-benes/TrapezoidDatapath.v" \
  OUTPUT_ROOT="$PWD/dc_output_datapath_external_benes" \
  scripts/scripts_trapezoid/run_dc.sh
```

Host code must supply verified 1664-bit A/B controls in each IP command and
split unroutable batches. `ExternalBenesSchedule` provides the software model;
this profile instantiates no online solver or route-control cache. See section
9.8 of `TRAPEZOID_IMPLEMENTATION.md`. DSP attributes require implementation
reports to confirm physical utilization; generation is not a device fit test.

Medium datapath profiles now default to `programmableMrn=false`: the MRN uses
its built-in per-mode policies and ignores programming writes while retaining
the port ABI, temporal node placement and pipeline stages. Small/other profiles
still default to programmable MRNs. To generate a separate programmable medium
reference, add `--programmable-mrn=true --output=target/medium-programmable`.
Section 9.9 documents the restricted deployment contract and cycle comparison.

Small:

```bash
SYNTH_PROFILE=small scripts/scripts_trapezoid/run_dc.sh
```

Paper or scaled-paper:

```bash
SYNTH_PROFILE=paper CLOCK_PERIOD_NS=2.0 \
  scripts/scripts_trapezoid/run_dc.sh
```

Reports are written to:

```text
dc_output_unified/<profile>_dc_output/
```

The main reports are `<top>_timing.rpt`, `<top>_area.rpt`,
`<top>_power.rpt`, `<top>_qor.rpt`, and `<top>_constraints.rpt`.
