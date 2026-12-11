# `augment` is applied at BEGIN time

Rakudo applies `augment class X { ... }` while it compiles the enclosing code,
so a statement that runs before the `augment` in source order already sees the
methods it adds and the roles it composes. mutsu applied it only when
execution reached the statement, so `say "x".hi` ahead of a later
`augment class Str { method hi { ... } }` died with "No such method".

The unit's BEGIN prologue (ADR-0134) now treats an `augment` as a BEGIN-time
declaration: a pre-pass wraps each `augment` statement in a `BEGIN` block, and
the prologue lifts it ahead of the unit's run time like any other BEGIN,
including one nested in a block passed to a routine. Colorizable's test suite
relies on this: its last subtest augments `Str` with `also does Colorizable`,
and an earlier subtest already calls `.is-colorized` on a plain `Str` (#20975).
