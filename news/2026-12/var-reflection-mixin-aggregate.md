# `@a.VAR.^mixin(R)` composes onto the Array

An Array's or Hash's `.VAR` is the aggregate itself in rakudo, so
`@a.VAR.^mixin(R)` mixes the role into the variable's Array. mutsu's `.VAR`
of an `@`/`%` variable is a reflection object, and `.^mixin` composed onto
that reflection, so the variable never saw the role. It now composes onto the
variable's aggregate, as `@a.VAR does R` in a trait already did.

Trait::Traced traces an `@`/`%` variable this way (`$variable.var.VAR.^mixin:
Container[...]`), so a traced top-level `my @a is traced` now reaches the
role's `STORE`. Its declarations in nested scopes still lose the role
(#21607), and the rest of its `@`/`%`/`&`/`our` cases wait on #21608-#21611
(#20492).
