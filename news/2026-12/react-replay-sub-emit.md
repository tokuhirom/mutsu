# An `emit` in a sub called by a supply's `whenever` body reaches the supply under `react`

A `whenever` body written in a `supply` block carries that block's emitter,
and the dispatch paths make it the active emitter while the body runs, so an
`emit` in a sub or method the body calls lands in the right supply. The path a
`react` takes to replay a static inner source (`Supply.from-list`) of such a
supply called the body without it, so the sub's `emit` died with "emit without
supply or react". JSON::Stream, whose parser emits from a method, never ran its
`whenever` bodies.

`call_react_callback`, which every `whenever` body and phaser dispatch goes
through, now re-establishes the stamped emitter itself. JSON::Stream's
`t/01-t.t`, `t/02-t.t` and `t/03-t.t` pass (#21449).
