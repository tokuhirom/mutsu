# A plain store into a `state` scalar writes through its cell directly

A `state $x` (named or the anonymous `$`) and a scalar a closure captured
live in a `ContainerRef` cell, and the frame's slot holds that cell. The
scalar-store fast path only served a slot holding a plain value, so every
`$x = <scalar>` into such a slot ran the whole `exec_set_local_op_inner`
cascade, about 2,200 instructions, to reach the one branch that matters for
it: the write through the cell.

`src/vm/vm_cell_scalar_store.rs` adds a lane for that store. It asks the same
predicates as the plain fast path (pending store flavours, the shared
metadata-lane list, the slot's type constraint, an inert payload, the env
overlay) and declines everything else: an itemized holder, a cell holding a
cell, a Proxy or a deferred hash entry, a different cell or a Proxy in the
overlay. The overlay test accepts the overlay's mirror of the very cell the
slot holds, which `StateVarInit` leaves there on every call; adopting it
changes nothing. The cell's own constraint is still checked by
`coerce_container_cell_store`.

Two smaller cuts on the same path:

- `publish_state_local` no longer re-inserts the slot's cell into the state
  store when the store already holds that same cell (a clone, a release and a
  second probe per store).
- `Value::is_bound_slice` on a cell read the content in place instead of
  cloning it.

callgrind, `profiling` build (line tables), slope between 20,000 and 100,000
iterations, against `main` built the same way:

| loop | `main` Ir/iter | after | change |
| --- | ---: | ---: | ---: |
| `sub foo () {$ = 42}; for ^N { $ = foo }` (roast `S04-declarations/state.t`) | 18,140 | 14,345 | -20.9% |
| `sub c () { state $n = 0; $n = $n + 1 }; for ^N { c() }` | 13,653 | 11,733 | -14.1% |

Part of [#7573](https://github.com/tokuhirom/mutsu/issues/7573). The
remaining terms of the `state.t` row are `StateVarInit` (two env probes and a
state-store probe per execution) and the call itself.
