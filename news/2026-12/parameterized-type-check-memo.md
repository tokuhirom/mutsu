# Parameterized type checks against instances are memoized

The instance type-check memo answers `type_matches_value(constraint,
value)` per (class, type) for one registry generation. It admitted only
nominal constraints, so a parameterized one ran the full check on every
call: `--> R[Int]`, a `R[Int] $x` parameter, or NativeCall's
`--> CArray[Str]` on #21074's Trie-creation-native `word-array`. The full
check builds the value's user-facing type name and walks role keys, about
57k instructions per check for `CArray[Str]`.

A parameterization `Base[A, B, ...]` of plain type names, checked against
an instance whose class decides its checks, is now admitted. That class
fixes its whole composition, role type arguments included. The key's type
half spells every name as the nominal type it means in the running scope,
whether the name itself or the type an import, package alias or type
capture binds it to. So `my R[T] $y` under a capture `T` of `Int` and of
`Str` never share an answer. Mixins, nested parameterizations, smileys
and value arguments keep the full check.

`word-array`'s return check went from ~68k to ~11k instructions.
