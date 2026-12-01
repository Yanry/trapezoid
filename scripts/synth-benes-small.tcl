# vivado -mode batch -source scripts/synth-benes-small.tcl
# Override BENES_RTL, BENES_PART, BENES_OUT and BENES_CLOCK_NS in the environment.
proc env_or {name fallback} {
    if {[info exists ::env($name)] && $::env($name) ne ""} {
        return $::env($name)
    }
    return $fallback
}

set repo_root [file dirname [file dirname [file normalize [info script]]]]
set rtl [file normalize [env_or BENES_RTL \
    [file join $repo_root src main resources rtl TrapezoidBenesRouteControl.sv]]]
set part [env_or BENES_PART xcu250-figd2104-2L-e]
set output [file normalize [env_or BENES_OUT \
    [file join $repo_root target benes-small-synthesis]]]
set period [env_or BENES_CLOCK_NS 10.0]
if {![file isfile $rtl]} { error "Missing solver RTL: $rtl" }
if {![string is double -strict $period] || $period <= 0} {
    error "BENES_CLOCK_NS must be positive"
}
file mkdir $output
create_project -in_memory -part $part
read_verilog -sv $rtl
set constraints [open [file join $output clock.xdc] w]
puts $constraints "create_clock -name clk -period $period \[get_ports clk\]"
close $constraints
read_xdc [file join $output clock.xdc]
synth_design -top TrapezoidBenesRouteControl -part $part \
    -mode out_of_context -generic LANES=16
report_utilization -file [file join $output utilization.rpt]
report_utilization -hierarchical -file [file join $output hierarchy.rpt]
report_timing_summary -file [file join $output timing.rpt]
write_checkpoint -force [file join $output solver.dcp]
set manifest [open [file join $output inputs.txt] w]
puts $manifest "RTL=$rtl\nPART=$part\nLANES=16\nCLOCK_NS=$period\nVIVADO=[version -short]"
close $manifest
puts "Single 16-lane solver reports written to $output"
