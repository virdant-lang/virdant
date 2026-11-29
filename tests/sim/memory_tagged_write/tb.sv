//! Sim-suite testbench: memory writes whose index unpacks a tagged
//! (`Valid[WriteReq]`) channel.
//!
//! The generated Verilog must apply exactly one range-select to a plain
//! identifier for the write index.  A chained part-select
//! (`cells[write[a:b][c:d]] <= v`) is rejected by iverilog at elaboration
//! ("All but the final index in a chain of indices must be a single
//! value, not a range") and silently mis-elaborated by yosys.

`timescale 10ns/1ns

module Tb;

    reg clock = 0;
    reg [13:0] write = 14'b0;
    reg [3:0] read_addr = 0;
    wire [7:0] read_data;

    \top::Top top (
        .clock(clock),
        .write(write),
        .read_addr(read_addr),
        .read_data(read_data)
    );

    always #5 clock = ~clock;

    // Encoding: tag "10" in [1:0], addr in [5:2], data in [13:6].
    task write_mem(input [3:0] addr, input [7:0] data);
    begin
        write = {data, addr, 2'b10};
        @(negedge clock);
        write = 14'b0;
        @(negedge clock);
    end
    endtask

    task expect_read(input [3:0] addr, input [7:0] expected);
    begin
        read_addr = addr;
        #1;
        if (read_data !== expected) begin
            $display("FAIL: cells[%0d] = %h, expected %h", addr, read_data, expected);
            $fatal;
        end
    end
    endtask

    initial begin
        $dumpfile("dump.vcd");
        $dumpvars(0, Tb);

        @(negedge clock);

        // Basic write and readback through the unpacked index.
        write_mem(4'd3, 8'hA5);
        expect_read(4'd3, 8'hA5);

        write_mem(4'd15, 8'h5A);
        expect_read(4'd15, 8'h5A);

        // Overwrite the first address.
        write_mem(4'd3, 8'hC3);
        expect_read(4'd3, 8'hC3);

        // An invalid tag must not write: seed the address, then write
        // through a channel whose tag is not "10".
        write_mem(4'd7, 8'h11);
        write = {8'hFF, 4'd7, 2'b01};
        @(negedge clock);
        @(negedge clock);
        expect_read(4'd7, 8'h11);

        $display("ALL OK");
        $finish;
    end
endmodule
