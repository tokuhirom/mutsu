# `.reverse` no longer writes into an Array's element vector

#21155 (ADR-19506): `.reverse` on an Array cloned the node and reversed its
raw element vector through `ArrayData::live_mut`, a writer that skips the
store primitive's `Nil` decay. The result is a `Seq`, not a store, so it now
reverses a plain copy of the live elements. `list.rs` drops out of the
`check-array-writes` baselines.
