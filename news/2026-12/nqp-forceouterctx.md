# `nqp::forceouterctx` re-points a routine's outer in place

`nqp::forceouterctx($do, $ctx)` now works (#11504, ADR-11504 §2.1 option A).
After the call, every holder of the routine reads its free variables from the
frame `$ctx` captured, as rakudo rewrites the code object's outer in place.

mutsu's code objects are immutable values that share one routine cell
(ADR-11827), and every call route already honours the cell's wrap chain. So the
op rebuilds the routine with its free variables taken from the context's frame
(a cell where the frame holds one, so a later assignment there is seen) and
binds it as the routine's `$!do` body, the mechanism
`nqp::bindattr($code, Code, '$!do', $body)` uses. A clone keeps the new outer.

`nqp::ctx` now records the static descriptor id of the code whose frame it
captured (ADR-21159), and the op refuses a context that is not a frame of the
code's static outer with a catchable error, where rakudo lets the next call
fail MoarVM's bytecode validation (`docs/rakudo-divergences.md` D8). Like
rakudo, only a code ref (a `$!do`) is accepted, not the `Code` object.

The `nqp::ctx` family moved into `src/runtime/repl_compiler/ctx.rs`, which
keeps `repl_compiler.rs` under 500 lines.
