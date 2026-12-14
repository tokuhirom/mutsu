# Raw Array slot writes are private to the value layer

The last four raw writes into an Array node's element vector outside
`src/value/` were in the nested index-assignment descent
(`vm_var_assign_index_named.rs`): two slot pointers for the next level of a
descent and two binds of a bare value. They now use the named raw writers
(`ArrayData::elem_slot_raw` and `ArrayData::replace_elem_raw`), so the
`check-array-writes` ratchet's baseline is empty.

With no user left outside the value layer, `ArrayData::items_raw_mut` is
removed and `ArrayData::live_mut` is `pub(super)`: the compiler now refuses a
raw slot write that skips ADR-0049's `Nil` decay anywhere else, and the
ratchet stays only as a net for a re-widened visibility. This completes
ADR-19506's slice 3 (`DerefMut` on `ArrayData` was removed earlier). Closes
#21155.
