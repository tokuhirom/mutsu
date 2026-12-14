# `$v.var = ...` in a variable trait keeps a typed variable's element type

A variable trait handler that assigned through `$v.var` (`trait_mod:<is>(Variable $v, ...)`)
turned a typed `@`/`%` variable such as `my Bool @b is env` into an untyped `Array`.
Inside a routine the declaring frame then refused it with "Type check failed in
binding; expected Positional[Bool]". The assignment now stores into the variable the
way `@b = ...` does: the elements are type-checked against the declared type, and
the variable keeps it. This fixes `Trait::Env` `t/09-basic-variable.rakutest`. Fixes #22153.
