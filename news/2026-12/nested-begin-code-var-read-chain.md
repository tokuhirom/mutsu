# A nested BEGIN reading `&name` through a call or a read-only chain runs at parse time

The loader installs the routines of the scopes around a program's nested
`BEGIN` for its run only, and keeps in the prologue a `BEGIN` that could keep
one of them past the run. That check counted every `&name` of a scope
routine, so `BEGIN $n = &f.candidates.elems` and `BEGIN $r = &f(21)` stayed in
the prologue, and every later nested `BEGIN` behind them (ADR-20786).

A call through the code object (`&f(...)`) outside a closure keeps only its
result, as `f(...)` does. A chain of read-only methods with no arguments that
ends in a plain value (`&f.candidates.elems`, `&f.signature.raku`,
`&f.name`, `&f.arity`) keeps nothing of the routine either. Both now run at
parse time; storing `&f`, handing it on, or calling it from a closure still
keeps the `BEGIN` in the prologue. `wrap` and `add_dispatchee` stay kept.

`t/control/begin-prologue-inner-calls.t` now keeps 2 BEGINs (#20166). The
check moved to `src/runtime/compile_time_begin_keeps.rs`.
