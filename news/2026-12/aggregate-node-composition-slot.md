# Array and Hash nodes get a role composition slot

ADR-20967 (accepted, option A) moves the role that `@a does R` gives an
array or hash onto the aggregate node itself, so every holder of the node
sees it, as Rakudo's in-place rebless does. Slice 1 adds the slot:
`ArrayData` and `HashData` now carry a `composition` field (one word, the
layers boxed behind it), traced by the collector as an ordinary edge of the
node.

The slot follows the node's identity by the same rule as its `WhichId`: a
Rust clone of the node is a new Raku object (a list assignment, a coercion,
a slice, a copy-on-write rebuild) and starts plain, while `adopt_state_from`,
the assignment that keeps the destination's identity, keeps the
destination's composition. Nothing writes the slot yet; slice 2 makes `does`
store into it and the dispatch readers view a composed node as a `Mixin`.
`ArrayData` grows from 224 to 232 bytes and `HashData` from 208 to 216.
