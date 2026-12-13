# Frame-bound built-ins are method-table rows (`Handler::Frame`)

ADR-21132 slice 4 (G1) gives the method table one more handler kind,
`Handler::Frame`, for the built-in methods whose fast path reads the calling
frame. A frame row has two functions: the frame path, which only the VM's
`CallMethod`/`CallMethodMut` ops run (through `method_table::invoke_frame`,
with a `CallFrameCtx` carrying the frame's `CompiledCode` and the call's bind
source), and a frame-free fallback that every other entry runs as an ordinary
interpreter row.

The by-name intercepts in the two call-method ops are gone. Their behaviour now
lives in rows:

- `Lock.protect` / `Lock::Async.protect`: the frame path runs a block literal of
  the calling frame inline, the fallback calls the block as a closure. Both
  share one body (`Interpreter::lock_protect_with`), so a type object invocant or
  a wrong argument is the same `X::Multi::NoMatch` from every entry.
- `Mu.WHO` on a pseudo-package: the frame path builds `MY`'s stash from the
  frame's locals, the fallback from the environment.
  `MY.^find_method('WHO')(MY)` used to die with "No such method"; it now answers
  a `PseudoStash`.
- `Stash.BIND-KEY` (the frame path shares the source variable's container),
  `Stash.ASSIGN-KEY` and `Stash.package_at_key`. A `CALLER::` receiver is
  classified by its spelling in the op, then answered by the same rows.
- A mutable QuantHash's `.pairs` pair already carried its weight's container
  (ADR-19693), so `Pair.value` now reads the live weight in the `Pair` row
  itself, from every entry, and the `CallMethodMut` intercept is gone.

Part of #11276 and #21132.
