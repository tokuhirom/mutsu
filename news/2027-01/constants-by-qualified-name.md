# A store to a constant named with its package

`K::B = 2` with `module K { constant B = 4 }` did nothing and said nothing. It dies with "Cannot modify an
immutable Int (4)", as `K::B += 2`, `K::B .= succ` and a store to an enum value or a class of a package do.
When the constant stands for an array or a hash, `K::B = ...`, `K::B[0] = ...` and `K::B<a>++` change it; they
were lost too. `K::B := 2` is refused at compile time.

A constant with a sigil was overwritten: `$K::B = 2`, `$K::B++`, `@K::C = 7` and `%K::D = ...` beside
`module K { constant $B = 1; constant @C = 1, 2; constant %D = a => 1 }` die now, also in a thread and for a
loaded module.
