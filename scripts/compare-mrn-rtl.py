#!/usr/bin/env python3
"""Cycle comparison of two generated small DualModeMrnTree implementations."""
import argparse
from pathlib import Path
import re
import subprocess


def module_ports(source):
    match = re.search(r"^module DualModeMrnTree \((.*?)\n\);", source, re.M | re.S)
    if not match:
        raise ValueError("DualModeMrnTree declaration not found")
    return re.findall(r"^\s*(input|output)\s+(\[[^\]]+\])?\s*(\w+)", match[1], re.M)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("--before", type=Path, required=True)
    parser.add_argument("--after", type=Path, required=True)
    parser.add_argument("--output", type=Path, default=Path("target/mrn-rtl-comparison"))
    parser.add_argument("--cycles", type=int, default=12000)
    args = parser.parse_args()
    if args.cycles < 4000:
        parser.error("--cycles must be at least 4000")
    output = args.output.resolve()
    output.mkdir(parents=True, exist_ok=True)
    before = args.before.read_text()
    after = args.after.read_text()
    ports = module_ports(before)
    if ports != module_ports(after):
        raise ValueError("Public MRN ports changed")
    modules = set(re.findall(r"^module (\w+)", before, re.M))
    tokens = re.compile(r"\b(?:" + "|".join(map(re.escape, sorted(modules))) + r")\b")
    (output / "before.v").write_text(tokens.sub(lambda m: "Reference_" + m[0], before))
    (output / "after.v").write_text(after)

    statements = ["module MrnCycleComparison;", "integer accepted=0, retired=0, temporal=0;"]
    inputs = []
    outputs = []
    for direction, width, name in ports:
        if direction == "input":
            statements.append(f"reg {width} {name}=0;")
            inputs.append(name)
        else:
            statements.append(f"wire {width} reference_{name}, optimized_{name};")
            outputs.append(name)
    for module, prefix in [("Reference_DualModeMrnTree", "reference_"),
                           ("DualModeMrnTree", "optimized_")]:
        connections = [f".{name}({name if direction == 'input' else prefix + name})"
                       for direction, _, name in ports]
        statements.append(module + " " + prefix + "dut(" + ",\n".join(connections) + ");")
    statements += ["always #5 clk=~clk;", "always @(posedge clk) if(!reset) begin"]
    for name in outputs:
        if name.startswith("io_output_payload_"):
            guard = "reference_io_output_valid"
        elif re.match(r"io_temporalOutputs_\d+_payload_", name):
            guard = "reference_" + name.split("_payload_")[0] + "_valid"
        else:
            guard = "1'b1"
        statements.append(f"if({guard}) assert(reference_{name}===optimized_{name}) "
                          f'else $fatal(1,"MRN mismatch: {name}: old=%h new=%h tag=%h valid0=%b/%b",'
                          f'reference_{name},optimized_{name},reference_io_output_payload_responseTag,'
                          'reference_io_output_payload_lanes_0_valid,optimized_io_output_payload_lanes_0_valid);')
    statements += ["if(io_input_valid && reference_io_input_ready) accepted++;",
                   "if(reference_io_output_valid && io_output_ready) retired++;"]
    for port in range(4):
        statements.append(f"if(reference_io_temporalOutputs_{port}_valid && "
                          f"io_temporalOutputs_{port}_ready) temporal++;")
    statements += ["end", "initial begin reset=1; repeat(3) @(negedge clk); reset=0;"]
    statements.append(f"for(integer cycle=0;cycle<{args.cycles};cycle++) begin @(negedge clk);")
    statements.append(f"if(cycle=={args.cycles // 2}) begin reset=1; repeat(3) @(negedge clk); reset=0; end")
    for prefix in ["io_input"] + [f"io_temporalInputs_{port}" for port in range(4)]:
        statements.append(f"if(!{prefix}_valid || reference_{prefix}_ready) begin")
        for name in inputs:
            if name.startswith(prefix + "_payload_"):
                statements.append(f"{name}=$urandom;")
        traffic = "($urandom%4!=0)" if prefix == "io_input" else "($urandom%16==0)"
        statements += [f"{prefix}_valid={traffic};", "end"]
    for name in inputs:
        if name.endswith("_ready"):
            statements.append(f"{name}=(cycle%73>=20 && $urandom%3!=0);")
        elif name.startswith("io_program_payload_"):
            statements.append(f"{name}=$urandom;")
    statements += [
        "io_program_valid=(cycle%29==0);",
        "io_program_payload_level=cycle%4;",
        "io_program_payload_node=$urandom%(16>>(io_program_payload_level+1));",
        "io_program_payload_subtreeBase=io_program_payload_node*(2<<io_program_payload_level);",
        "io_program_payload_subtreeLength=(cycle%5==0) ? 0 : 2<<io_program_payload_level;",
        "io_program_payload_routeMode=(cycle%3==0) ? 1 : 0;",
        "io_program_payload_routeShift=$urandom%(2<<io_program_payload_level);",
        "io_program_payload_temporalEnable=(io_program_payload_level==0 && io_program_payload_node<4);",
        "io_program_payload_temporalOwner=io_program_payload_temporalEnable ? io_program_payload_node : 4;",
        "end",
        'assert(accepted>10 && retired>10 && temporal>10) else $fatal(1,"insufficient activity: %0d/%0d/%0d",accepted,retired,temporal);',
        '$display("PASS MRN cycles: spatial accepted=%0d retired=%0d temporal=%0d",accepted,retired,temporal);',
        "$finish; end",
        f'initial begin #{(args.cycles + 100) * 10}; $fatal(1,"timeout"); end',
        "endmodule",
    ]
    (output / "compare.sv").write_text("\n".join(statements) + "\n")
    with (output / "build.log").open("w") as log:
        subprocess.run(["verilator", "--binary", "--timing", "--assert", "-Wno-fatal",
                        "--top-module", "MrnCycleComparison", "-j", "2", "--Mdir", str(output / "obj"),
                        str(output / "before.v"), str(output / "after.v"), str(output / "compare.sv")],
                       stdout=log, stderr=subprocess.STDOUT, check=True)
    result = subprocess.run([str(output / "obj/VMrnCycleComparison")],
                            stdout=subprocess.PIPE, stderr=subprocess.STDOUT, text=True)
    (output / "simulation.log").write_text(result.stdout)
    print(result.stdout, end="")
    result.check_returncode()


if __name__ == "__main__":
    main()
