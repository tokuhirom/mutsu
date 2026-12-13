# A mainline block's `my class` no longer leaks into unit-level routines

A routine declared at the unit's top level that names a type, such as
`sub g { K.n }` beside `class K`, answered the block's own `my class K` when
it was called from inside a block that declares one (#20766). Rakudo resolves
`K` lexically, so `g` always sees the unit's `K`.

This is the type half of ADR-20766. The unit's hide set for top-level
routines (the names only nested blocks declare, #13604) now also holds a
block's `my class`/`my role` spellings and their type-only keys, even where
the unit declares a package type of the same name; a hidden name falls
through to the package type. The block itself, and the routines and closures
declared in it, still see the block's type.
