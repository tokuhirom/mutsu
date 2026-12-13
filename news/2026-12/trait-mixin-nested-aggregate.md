# A role a variable trait mixes into a nested `@`/`%` declaration stays

A variable trait that mixes a role into an `@` or `%` variable
(`$v.var.VAR.^mixin: R`) only reached a top-level declaration. In a bare
block, a block called later or a sub, the BEGIN prologue copied the static
cell's contents into a fresh Array or Hash per entry, so the role was lost
(#21607).

The lifted trait body now binds the mixed aggregate back into the static
cell, and each entry's declaration binds a clone of it, which keeps the role,
as rakudo clones the static container with its type. The initializer then
goes through the role's `STORE`.

Trait::Traced's traced `@`/`%` declarations now reach its `STORE` from its
test helper's blocks, where they fail on #21619 instead of silently not tracing.
