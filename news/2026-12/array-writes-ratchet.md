# Raw Array element writes are named and ratcheted

ADR-19506 slice 2. `ArrayData::items_mut` handed every caller the raw element vector, so any
writer could store a `Nil` past ADR-0049's decay without naming it. It is now private to the
value layer. Writers outside `src/value/` use named entries instead: `try_grow_with` (through
`Interpreter::autoviv_grow`) for hole-filling growth, `replace_items_raw` for a whole-contents
replacement with element values, `clear_items`, and `items_raw_mut` for the slot-level nqp,
binding and cell-promotion writers whose `Nil` is legal. `make check-array-writes` counts
`items_raw_mut()` and `live_mut()` outside `src/value/` against a per-file baseline in
`scripts/array-writes.d/` (one file per source file, so parallel PRs do not collide); the
baseline shrinks as slice 3 removes `DerefMut` and moves the remaining writers onto the store
primitive.
