# A sigilless parameter's readonly verdict lives in its frame's record

A sigilless parameter (`\v`) is readonly when it is bound to a value and
writable when it is bound to a container. That verdict is known only when the
binder runs. Before this change, only the positional-light call path kept it
outside the env, in a four-entry record keyed by name on
`Interpreter.lexicals`. Each light call saved and restored that record itself.
Every other frame kind left the verdict in an env marker, and the call sites
of those frames never dropped a readonly source.

This is stage 2b of ADR-19693. The verdict is now a slot bitmap
(`SlotVerdicts`) that the slot stack keeps for the executing frame.
`Locals::push_frame` saves the caller's record in the `CallerFrame` handle,
and `pop_frame` puts it back. Every frame that opens a slot window therefore
saves and restores the verdicts with its record, and no state on
`Interpreter` is involved (ADR-19693 D3). The general binders also record the
verdicts they bound: the closure, named-function and method-dispatch binders.
A call site's decode then drops a readonly sigilless parameter's source by
the slot's bit, whichever binder bound the frame. The old four-parameter
limit is gone, too: a frame keeps verdicts for up to 64 slots.

`t/vm/binding/rw-arg-sigilless-frame-verdicts.t` pins rakudo's answers for
light, nested, general, method and pointy-block frames, mixed verdicts in one
frame, multi dispatch, and a fifth sigilless parameter.
