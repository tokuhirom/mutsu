# Method kernels read attributes without the read-guard registry

A method kernel -- the compiled form a small arithmetic or string method runs
as -- reads `$!x` and generated accessors straight from the receiver's slots.
Each read took a full `AttrReadGuard`: the read lock plus two thread-local
round trips to register the guard in `HELD_READ_CELLS`, the registry that lets
a write made *during* a read defer instead of self-deadlocking.

These reads look at the layout id, the overflow map and one slot, and nothing
in them can write through the object, so they now run under
`InstanceAttrs::peek`, a plain read lock. On `bench-class` a kernel accessor
read went from 318 to 206 instructions (callgrind); the run as a whole from
201.5M to 198.6M instructions, and `method-call` from 134.1M to 129.8M.
