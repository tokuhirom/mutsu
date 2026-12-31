# `with EXPR -> $_ { ... }` runs its block without a bind

A read-only `-> $_` of `given`, `with` and `if` whose block only reads `$_`
keeps it in a local slot, as the block without a parameter does.
