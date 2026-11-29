`timescale 10ns/1ns

// Testbench for nested constructor pattern matching.
//
// `req` is a Valid[Op], packed LSB-first as:
//   [1:0]  Valid tag (one-hot: @Valid is slot 1)
//   [3:2]  Op tag    (one-hot: @Read is slot 0, @Write is slot 1)
//   [11:4] ReadReq.addr / WriteReq.addr
//   [19:12] WriteReq.data
//
// The DUT latches on posedge clock:
//   reset          -> 0
//   @Invalid()     -> 0
//   @Valid(@Read)  -> addr + 1
//   @Valid(@Write) -> data

module Tb;
    reg         clock = 0;
    reg         reset = 0;
    reg  [19:0] req   = 0;
    wire  [7:0] result;

    \top::Top dut(
        .clock(clock),
        .reset(reset),
        .req(req),
        .result(result)
    );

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

    always begin
        #1 clock = ~clock;
    end

    initial begin
        $dumpfile("build/dump.vcd");
        $dumpvars(0, Tb);

        do_reset;

        // After reset: last_result = 0
        if (result !== 8'd0) $fatal(1, "After reset: result should be 0");

        // @Valid(@Read(addr = 5)): bit1 = Valid tag, bit2 = Read tag.
        req = 20'b0000_0000_0000_0101_0110;
        @(posedge clock);
        #0.1;
        if (result !== 8'd6) $fatal(1, "@Valid(@Read(5)) should give addr + 1 = 6");

        // @Valid(@Write(addr = 7, data = 0x42)): bit1 = Valid, bit3 = Write.
        // If the inner @Read tag were still don't-care, this would have
        // matched the Read arm instead (addr + 1 = 8).
        req = 20'b0100_0010_0000_0111_1010;
        @(posedge clock);
        #0.1;
        if (result !== 8'h42) $fatal(1, "@Valid(@Write(..., 0x42)) should give data = 0x42");

        // @Invalid(): one-hot tag, slot 0 -> bit 0 set.
        req = 20'b0000_0000_0000_0000_0001;
        @(posedge clock);
        #0.1;
        if (result !== 8'd0) $fatal(1, "@Invalid() should give 0");

        // Back to a Read: the nested pattern still binds correctly.
        req = 20'b0000_0000_0000_0011_0110;
        @(posedge clock);
        #0.1;
        if (result !== 8'd4) $fatal(1, "@Valid(@Read(3)) should give addr + 1 = 4");

        $display("DONE");
        $finish;
    end
endmodule
