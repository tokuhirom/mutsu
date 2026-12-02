# `IterationBuffer.Slip` shares the buffer instead of copying it

Rakudo builds `IterationBuffer.Slip` as a Slip whose `$!reified` is the buffer itself, so the call is O(1) and a later `push` shows through. mutsu's Slip was always an owned element vector, so `.Slip` copied the buffer. That was O(n) (≈ 0.25 ms per call on a 100,000-element buffer), and the Slip missed later pushes: `$s.elems` was `3` where rakudo says `4`.

A Slip can now also share an `ArrayData` node (ADR-17658, option B):

- a new NaN-box kind, `SlipShared` / `SlipSharedItemized`, packs the node with the same `Gc<ArrayData>` helpers the array kinds use, with no new `unsafe` block;
- `ValueView::Slip` carries `SlipItems`, either an owned `Arc` vector or a shared node, and dereferences to the live element slice, so consumers read both alike;
- only `IterationBuffer.Slip` makes a shared Slip. Every other Slip keeps its `Arc` storage and cost.

Two Slips of one buffer share an identity (`docs/rakudo-divergences.md` D7).
