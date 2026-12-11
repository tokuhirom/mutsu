# `augment` is applied at BEGIN time

Rakudo applies `augment class X { ... }` while it compiles the enclosing code,
so a statement that runs before the `augment` in source order already sees the
methods it adds and the roles it composes. mutsu applied it only when
execution reached the statement, so `say "x".hi` ahead of a later
`augment class Str { method hi { ... } }` died with "No such method".

The unit's BEGIN prologue (ADR-0134) now treats an `augment` as a BEGIN-time
declaration. At the unit's top level it bounds the prologue like a `use` or a
`constant`; nested in a block (one passed to `subtest`, say) it is lifted the
way a nested `BEGIN` is, but as the declaration itself, so its own errors stay
`X::Augment::*` rather than `X::Comp::BeginTime`. An `augment` whose methods
close over a lexical of an enclosing routine stays in place, where that
routine's frame exists. Colorizable's test suite
relies on this: its last subtest augments `Str` with `also does Colorizable`,
and an earlier subtest already calls `.is-colorized` on a plain `Str` (#20975).

Two gaps behind it are fixed too: `also does R;` in an `augment` body now
composes the role (only a `does R` on the declaration did before), and a role
method composed onto a built-in type that calls the role's own private method
(`self!scan-string` on a `Str`) finds it, instead of dying with "must be fully
qualified".
