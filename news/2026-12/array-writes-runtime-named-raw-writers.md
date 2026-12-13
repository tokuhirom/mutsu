# The run-time layer names every raw Array element write

ADR-19506 slice 3 (#21155) brings the `check-array-writes` ratchet toward
zero. The 27 raw element writes left in `src/builtins/` and `src/runtime/`
now go through a named writer in `src/value/array_raw_writes.rs`, each
saying why no `Nil` decay applies:

- `rewrite_items_raw`: an element-wise rewrite with values that are already
  element values (`.clone`'s row copy and decont, cell boxing, a CArray
  writeback, a Proxy fetch, shaped-row metadata).
- `replace_elem_raw`: one slot write that is not a store (a cell promotion, a
  hole marker, a rebuilt row, `nqp::bindpos`).
- `elem_slot_raw`: descending into a row of a multidimensional write or
  delete.
- `assign_elem_through_raw`: a store through a bound element cell whose value
  is already checked.
- `edit_items_raw`: a whole-vector editor (the nqp list ops, a CArray's
  address table).

`reverse` and `sort` on an Array reorder a copy of the elements, as the
method forms already do. 21 baseline files are gone. The `src/vm/` files
remain.
