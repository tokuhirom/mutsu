# `given $x` binds `$_` to `$x`'s container

`given $x { ... }` and `with $x { ... }` now bind the body's `$_` to `$x`'s
own container, as rakudo does, instead of copying the value and writing it
back by name at each `$_ = ...`. Every route a write can take through `$_`
now reaches `$x`: a sigilless parameter it is passed to
(`sub bump(\x) { x = x + 1 }; given $t { bump($_) }`), a closure or thread
that captured `$_`, a nested topicalizer, a `when` arm, `do given` and the
`given` statement modifier. `$x`'s type constraint now checks an assignment
through `$_`, and `$_.VAR.name` is `$t` (#19585).

The source scalar is promoted to a shared cell, the same mechanism a
sigilless or `is rw` argument already uses, so a topicalizer in a loop reuses
one cell. Three older divergences in the same area -- a read-only source, a
`$_ :=` rebind and `tr///` on the topic -- are #19597.
