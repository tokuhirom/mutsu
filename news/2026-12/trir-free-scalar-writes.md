# TRIR writes a free scalar through its shared cell

A TRIR routine that assigned a variable of an enclosing scope declined
(`assignment to non-local comma`). JSON::Fast's `pretty-positional` and
`pretty-associative` do that on every call: they widen and narrow the
encoder's `$comma`. This is ADR-20992 B.3's write half (#20992).

The assignment now compiles to `StoreOuter`, which writes through the
variable's shared cell. The seed admits the call only when the variable
resolves to a cell, so the write lands where the untyped path's would. A
binding that is not a cell declines the call before the body runs. The store
checks the cell's own constraint with the same routine the untyped container
store uses (`coerce_container_cell_store`), so a nominal type, a native type
and a `where` subset fail the same way. The write follows the variable's
binding: an alias to another variable's container writes that container, and
a Proxy runs its STORE. A check or a STORE that can run code first pushes the
deferred routine-stack entries.

While pinning this, an anonymous `where` subset in that store's type-check
message read `__mutsu_anon_subset_0` instead of `<anon>`. The message builder
now spells it the way every other assignment path does.

`pretty-*` still decline on their `for` loop (B.2).
`t/vm/codegen/adr20992-trir-outer-store.t` pins TRIR on, TRIR off and
rakudo's transcript, and checks that the writers are entered.
