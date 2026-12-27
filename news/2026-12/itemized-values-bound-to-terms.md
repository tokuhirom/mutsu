# `$(EXPR)` is a Scalar of its own when it is bound

`my \x = $(1, 2)`, `for $($s) -> \x { ... }` and `$(...)` bound with `:=` now
bind the item's container: the variable's own Scalar where the expression names
one, and a fresh Scalar otherwise. `.VAR` reports `Scalar`, and an assignment to
the name goes into that container.

A `for` loop whose sigilless parameter has the name of an earlier read-only term
(`{ my \x = 1 }; for @a -> \x { x = 6 }`) also writes to the element again,
instead of dying with "Cannot modify an immutable Int".
