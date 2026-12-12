# The function table has no `Deref` to its map any more

`FunctionTable` used to deref to its `FxHashMap`, so any code holding the
registry could read or enumerate the routine map directly. ADR-19845 defers a
precompiled unit's routine registrations to the first lookup of their name, and
that is only sound if every read of the table passes a point where the pending
registrations can be materialized first.

The `Deref` is gone. Reads now name what they read: one key (`get`,
`contains_key`) or the whole table (`iter_all`, `keys_all`, `values_all`,
`len_all`). The roughly 80 read sites the compiler found were converted
mechanically, with no change in behaviour. A raw access that bypasses the
accessors is now a compile error, which is how ADR-19845 §3.1 enforces its
invariant. This is slice 1 of #19845.
