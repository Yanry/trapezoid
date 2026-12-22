#!/usr/bin/env bash
# Compare actual controls (including don't-care positions) to v0.103.
set -euo pipefail
cd "$(dirname "${BASH_SOURCE[0]}")/.."
rtl=src/main/resources/rtl/TrapezoidBenesRouteControl.sv
build=target/folded/solver
mkdir -p "$build"
git show "6ee98274aa84fcfe59ba85b7cfeaafff2f1d0670:$rtl" |
  sed 's/module TrapezoidBenesRouteControl/module ReferenceBenes/' > "$build/ReferenceBenes.sv"

cat > "$build/compare.sv" <<'SV'
module compare;
    bit clk, reset, start, ready;
    bit [127:0] valid;
    bit [895:0] src;
    wire ar, br, av, bv, ok1, ok2;
    wire [1663:0] a, b;
    wire [31:0] ac, bc, ab, bb;

    ReferenceBenes reference(clk, reset, start, ar, valid, src, av, ready, a, ok1, ac, ab);
    TrapezoidBenesRouteControl #(.SEARCH_PARALLELISM(32)) folded(
        clk, reset, start, br, valid, src, bv, ready, b, ok2, bc, bb);

    task automatic tick;
        #1; clk = 1; #1; clk = 0; #1;
    endtask

    integer passed, back, limit, lastBack, shift, step;
    initial begin
        reset = 1;
        tick();
        reset = 0;
        for (integer t = 0; t < 320; t++) begin
            if (!ar || !br) $fatal(1, "not ready for request %d", t);
            start = 1;
            ready = 0;
            shift = $urandom_range(127);
            step = 1 + 2 * $urandom_range(63);
            for (integer i = 0; i < 128; i++) begin
                valid[i] = 1;
                case (t % 8)
                    0: src[i*7+:7] = 7'(shift);
                    1: src[i*7+:7] = 7'((i*step+shift)%128);
                    2: begin valid[i] = $urandom_range(3) == 0; src[i*7+:7] = 7'((i*step+shift)%128); end
                    3: src[i*7+:7] = 7'((i/4+shift)%128);
                    4: begin valid[i] = i < 12; src[i*7+:7] = 7'($urandom_range(7)); end
                    5: begin valid[i] = i < 20; src[i*7+:7] = 7'($urandom_range(15)); end
                    6: begin valid[i] = i < 16; src[i*7+:7] = 7'(i/2); end
                    7: begin valid[i] = i < ((t/8)%10); src[i*7+:7] = 7'($urandom_range(127)); end
                endcase
            end
            tick();
            start = 0;
            limit = 0;
            while (!av || !bv) begin
                tick();
                if (++limit > 150000) $fatal(1, "timeout %d", t);
            end
            if (ab != lastBack) back++;
            lastBack = ab;
            if (ok1) passed++;
            repeat (3) begin
                if (!av || !bv || ok1 != ok2 || a != b || ab != bb)
                    $fatal(1, "mismatch %d", t);
                tick();
            end
            ready = 1;
            tick();
        end
        if (passed == 0 || passed == 320 || back == 0) $fatal(1, "insufficient route coverage");
        $display("320 routes, success=%d backtracking=%d search cycles old=%d new=%d",
            passed, back, ac, bc);
        $finish;
    end
endmodule
SV
verilator --binary --timing -j 4 --top-module compare --Mdir "$build/obj_dir" \
    "$build/compare.sv" "$build/ReferenceBenes.sv" "$rtl" > "$build/build.log"
"$build/obj_dir/Vcompare" | tee "$build/result.log"
