# Vivado out-of-context comparison of generated deployment RTL.
# FPGA_RTL_DIR, FPGA_OUT, FPGA_PART, FPGA_CLOCK_NS, FPGA_ROUTE=0/1.
proc env_or {name fallback} {
    if {[info exists ::env($name)] && $::env($name) ne ""} {
        return $::env($name)
    }
    return $fallback
}
set repo_root [file dirname [file dirname [file normalize [info script]]]]
set rtl_dir [file normalize [env_or FPGA_RTL_DIR [file join $repo_root generated-unified-small]]]
set output [file normalize [env_or FPGA_OUT [file join $repo_root target fpga-area-small]]]
set part [env_or FPGA_PART xcu250-figd2104-2L-e]
set period [env_or FPGA_CLOCK_NS 10.0]
set do_route [env_or FPGA_ROUTE 0]
if {![string is double -strict $period] || $period <= 0} {error "Invalid FPGA_CLOCK_NS"}
if {$do_route ni {0 1}} {error "FPGA_ROUTE must be 0 or 1"}
foreach name {UnifiedEndToEndSystem.v TrapezoidSram.v TrapezoidBenesRouteControl.sv} {
    if {![file isfile [file join $rtl_dir $name]]} {error "Missing RTL: $name in $rtl_dir"}
}
file mkdir $output
create_project -in_memory -part $part
read_verilog [file join $rtl_dir UnifiedEndToEndSystem.v]
read_verilog [file join $rtl_dir TrapezoidSram.v]
read_verilog -sv [file join $rtl_dir TrapezoidBenesRouteControl.sv]
set xdc [open [file join $output clock.xdc] w]
puts $xdc "create_clock -name clk -period $period \[get_ports clk\]"
close $xdc
read_xdc [file join $output clock.xdc]
synth_design -top UnifiedEndToEndSystem -part $part \
    -mode out_of_context -flatten_hierarchy rebuilt
report_utilization -file [file join $output synth_utilization.rpt]
report_utilization -hierarchical -file [file join $output synth_hierarchy.rpt]
report_timing_summary -file [file join $output synth_timing.rpt]
write_checkpoint -force [file join $output synth.dcp]
if {$do_route} {
    opt_design
    place_design
    route_design
    report_utilization -file [file join $output routed_utilization.rpt]
    report_utilization -hierarchical -file [file join $output routed_hierarchy.rpt]
    report_timing_summary -file [file join $output routed_timing.rpt]
    write_checkpoint -force [file join $output routed.dcp]
}
set manifest [open [file join $output inputs.txt] w]
puts $manifest "RTL_DIR=$rtl_dir\nPART=$part\nCLOCK_NS=$period\nROUTE=$do_route\nVIVADO=[version -short]"
close $manifest
puts "Unified FPGA comparison reports: $output"
