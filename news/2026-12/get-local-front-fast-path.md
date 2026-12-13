# A plain local read no longer enters the full `GetLocal` handler

`GetLocal` is the VM's most frequent opcode. A plain scalar read already took
a fast path, but that path sat inside a large handler, and about half of each
read's ~100 instructions went to that function's own entry and exit.

The fast path's conditions are now asked in the small dispatch front. The
slot-only ones (no attribute slot, no sigilless parameter shadowing a captured
name) are folded into the chunk's per-slot read memo, so a plain read costs
one memo load plus the runtime latch check before it pushes the value. Every
other read still goes through the full handler.
