# A cell store writes through the slot's own handle

The `$x = <scalar>` store into a slot that holds its variable's cell (a
`state $x`, or a scalar a closure captured) cloned the slot's `Gc` handle. It
needed the clone to call the `&mut self` coercion (`coerce_container_cell_store`),
and released it after the store. The clone and the release cost more than the
store itself. A cell that is not readonly and checks no constraint is stored
as is by that coercion, so it is now written through the borrowed handle. A
constrained or readonly cell still takes the coercion.

`CompiledCode::state_key_for_slot`, which every store to a `state` slot asks,
also walks a chunk's few (at most eight) state locals now. It no longer
validates the op-scan index and hashes the slot.

Callgrind, profiling build, second run after the build, 200k iterations of
`sub foo () {$ = 42}; for ^N { $ = foo }` (the hot line of
`roast/S04-declarations/state.t`):

- 1,450.7M Ir before;
- 1,439.9M Ir with the `state_key_for_slot` walk;
- 1,393.1M Ir with the handle store as well.

That is -4.0% here, and -30.8% against the 2,014.3M before #20760.
Refs #7573.
