# react honours .head(N) on a Supply.interval source

`react { whenever Supply.interval(0.05).head(2) { ... } }` never ended: the
`whenever` got every tick, `0 1 2 3 ...` (#21769). A `.head(N)` over a
channel-backed source keeps its limit for the tap to apply, and the react
applied it only to values arriving through a `Supplier`, not to the receiver
that delivers an interval's ticks.

The receiver path now dispatches through the same emit step, so the limit
ends the `whenever` and runs its `LAST` phaser, also inside a `supply` block.
