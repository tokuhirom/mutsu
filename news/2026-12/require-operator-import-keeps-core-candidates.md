# An operator a `require` imports no longer hides the core operator

`try require ::('Telemetry') <&infix:<->>; say 3 - 1` died with "Cannot resolve caller infix:<->(Int:D, Int:D)" (#22166). The listed operator was bound as a lexical holding only the module's candidates, so every `-` in the scope lost the core ones. The same happened inside a block-scoped `require`.

A listed operator's candidates now join the operator's dispatch, as a `use` that imports them does: the importing unit is recorded for the module's candidates, and the arithmetic ops consult them. `3 - 1` and `Telemetry - Telemetry` both work, which Bench's `t/telemetry.t` needs.
