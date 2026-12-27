# A `when` block's own `CATCH` and `CONTROL` handle what it throws

`given 1 { when 1 { CATCH { default { say "caught" } }; die "x" } }` died with `x`: the handlers of a `when` block were
ignored. They now work as in any other block, with `next`, `.resume`, `proceed` and `succeed`. A `default` block with a
`CATCH` answers its last value, where it answered `Any`.

The value of the last statement is now sunk in a program or bare block that has a `CATCH`, and in the block of a
`start { ... }` that is a statement of its own. A `Failure` there is reported instead of being lost.
