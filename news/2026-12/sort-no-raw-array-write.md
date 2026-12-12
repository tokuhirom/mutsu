# `.sort` no longer writes into an Array's element vector

#21155 (ADR-19506): `.sort` on an Array copied the whole node and sorted
its raw element vector through `ArrayData::live_mut`, a writer that skips
the store primitive's `Nil` decay. The result is a `Seq`, not a store, so
the sort now runs on a plain copy of the live elements and builds the `Seq`
from it. `sort.rs` drops out of the `check-array-writes` baselines
(`scripts/array-writes.d/`), whose files are deleted as their writers move.
