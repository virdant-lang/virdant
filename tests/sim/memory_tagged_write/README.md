# memory_tagged_write

Behavioral test of writing a `memory` with an index unpacked from a tagged
(`Valid[...]`) channel.

Unpacking `req->addr` from `@Valid(req)` on a `Valid[WriteReq]` channel
produces a chain of slices on the channel word. The normalizer must lift
every slice but the last into a temp wire, because chained part-selects
(`cells[write[a:b][c:d]] <= v`) are not legal Verilog: iverilog rejects
them at elaboration ("All but the final index in a chain of indices must
be a single value, not a range") and yosys can silently mis-elaborate
them to a different bit range.

The testbench writes through the unpacked index, reads values back, and
checks that an invalid tag does not write. See `CHAINED_SELECT_BUG.md`
in the repository root for the original investigation.
