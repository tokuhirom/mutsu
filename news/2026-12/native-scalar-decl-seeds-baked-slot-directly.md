# A per-iteration native scalar declaration seeds its baked slot directly

`my int $m = ...` (and the other `int`/`num`/`str` family types) declared in a
hot loop body ran its `SetVarTypeScoped` op through the general path every
iteration: it re-derived that the slot's constraint is baked (ADR-21148 stage 2),
resolved the plain constraint, re-checked the env-free declaration lane and
asked the subset registry for the native zero. Now a declaration whose slot is
baked with this very constraint, env-free and of a native type takes one lane
that writes the native zero into the slot and returns.

On the per-iteration `my int` loop from #18034 (release, callgrind slope over
20k vs 120k iterations) this goes from 5,586 to 4,939 instructions per
iteration (−11.6%). Red's `property-ranges` scan over all code points drops from
about 0.72-0.83 s to 0.62-0.65 s.
