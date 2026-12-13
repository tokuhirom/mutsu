# The VM names its raw Array element writes too

The second half of ADR-19506 slice 3's `src/` sweep (#21155): the 28 raw
element writes in eleven `src/vm/` files move onto the named raw writers of
`src/value/array_raw_writes.rs`, and their `check-array-writes` baselines are
deleted. Only `vm_var_assign_index_named.rs`'s baseline is left, which
another lane is working on. No writer gained or lost a `Nil` decay.
