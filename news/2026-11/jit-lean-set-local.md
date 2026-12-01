# A JIT scalar store skips the questions its slot already answered

`$checksum += $desc.chars` in a hot JIT loop ended in a `SetLocal` shim that
re-entered the interpreter's store path through three wrapper layers. On
every store that path asked the full list of the scalar fast path's
questions, even though several of them have the same answer for the whole
life of the chunk:

- the slot's binding description;
- its declared constraint;
- the chunk's `our` locals;
- whether the slot mirrors into the env;
- whether it is a `state` variable.

A store site now settles those once, when the JIT compiles it
(`vm_lean_store_slot::LeanStoreSlot`). A site whose answers are all "nothing
to do" calls a lean shim. That shim asks only the dynamic questions, in the
same order and through the same code: a const-generic instantiation of
`exec_set_local_scalar_fast`, inlined into the shim. Any store a dynamic
question declines falls back to the ordinary path.

A store went from about 470 to about 240 instructions. bench-class's warm
workload went from 93.73M to 91.85M instructions (−2.0%, callgrind).
