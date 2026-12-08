`timescale 10ns/1ns

// Type ascription patterns must behave exactly like plain variable
// patterns at simulation time: `@Valid(x : Word[4])` binds x to the
// payload.

module Tb;
    reg  clock = 0;
    reg  reset = 0;
    reg  [3:0] sel = 0;
    wire [3:0] comb_out;

    \top::Top dut(
        .clock(clock),
        .reset(reset),
        .sel(sel),
        .comb_out(comb_out)
    );

    always begin
        #1 clock = ~clock;
    end

    task do_reset;
    begin
        reset = 0;
        #0.1;
        @(posedge clock);

        reset = 1;
        #0.1;
        @(posedge clock);

        reset = 0;
        #0.1;
        @(posedge clock);
    end
    endtask

    task check(input [3:0] sel_val, input [3:0] comb_expect,
               input [3:0] stmt_expect, input [3:0] expr_expect);
    begin
        sel = sel_val;
        #0.1;
        if (dut.comb_out !== comb_expect) begin
            $display("FAIL: sel=%0d comb_out = %0d, expected %0d", sel_val, dut.comb_out, comb_expect);
            $fatal;
        end
        @(posedge clock);
        #0.1;
        if (dut.seq_stmt !== stmt_expect) begin
            $display("FAIL: sel=%0d seq_stmt = %0d, expected %0d", sel_val, dut.seq_stmt, stmt_expect);
            $fatal;
        end
        if (dut.seq_expr !== expr_expect) begin
            $display("FAIL: sel=%0d seq_expr = %0d, expected %0d", sel_val, dut.seq_expr, expr_expect);
            $fatal;
        end
    end
    endtask

    initial begin
        $dumpfile("dump.vcd");
        $dumpvars(0, Tb);

        do_reset;

        // sel = 0 wraps to @Invalid(): all outputs are 0.
        check(4'd0, 4'd0, 4'd0, 4'd0);
        // sel = 3 wraps to @Valid(3): +1, bind, -1.
        check(4'd3, 4'd4, 4'd3, 4'd2);
        check(4'd9, 4'd10, 4'd9, 4'd8);

        $display("DONE");
        $finish;
    end
endmodule
