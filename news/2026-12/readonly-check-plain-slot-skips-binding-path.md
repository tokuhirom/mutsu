# A readonly check on a plain local slot skips the binding-cell path

Every whole-variable assignment runs `CheckReadOnly` first. Its fast gate
clears in a few loads, but only while no readonly binding cell exists
anywhere in the process (`readonly_binding_cells_possible`). Upstream `Test`
makes such cells. So in every file that loads it, each `$x += ...` took the
gated path: a probe for a lean readonly term, a probe for a light sigilless
mark, a probe of the slot index, a look at the slot's binding, and a probe of
the readonly registry.

For a name that owns exactly one local slot, and that slot holds no cell,
the gated path's binding-cell question has no answer. So the fast gate now
asks that instead of the process-wide latch, and every other condition of the
gate stays as it was (#7565).

On #7565's loop (callgrind slope over 200→1000 iterations,
`MUTSU_JIT=off MUTSU_GC=off`, profiling build), the `use Test` tax goes from
4,072 to 3,875 Ir per iteration measured on the slice's own base, about 200
instructions for the loop's two `+=` statements.
