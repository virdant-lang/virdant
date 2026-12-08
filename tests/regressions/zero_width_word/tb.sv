`timescale 10ns/1ns

// Testbench for the zero-width Word[0] corners.  The DUT should compile
// and run; today the generated Verilog is rejected by iverilog.
module Tb;
    reg         clock = 0;
    reg         reset = 0;
    wire [9:0]  exit;

    \zero_width_word::Top dut(
        .clock(clock),
        .reset(reset),
        .exit(exit)
    );

    always begin
        #1 clock = ~clock;
    end

    initial begin
        reset = 1;
        #0.1;
        @(posedge clock);
        reset = 0;
        @(posedge clock);
        @(posedge clock);
        #0.1;
        if (exit[9] !== 1'b1) $fatal(1, "exit should be @Valid after 2 cycles");
        if (exit[7:0] !== 8'd0) $fatal(1, "exit code should be 0");
        $display("DONE");
        $finish;
    end
endmodule
