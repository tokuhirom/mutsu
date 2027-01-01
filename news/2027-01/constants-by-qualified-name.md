# A store to a constant named with its package

`K::B = 2` with `module K { constant B = 4 }` did nothing and said nothing. It dies with "Cannot modify an
immutable Int (4)", as `K::B += 2`, `K::B .= succ` and a store to an enum value or a class of a package do.
When the constant stands for an array or a hash, `K::B = ...`, `K::B[0] = ...` and `K::B<a>++` change it; they
were lost too. `K::B := 2` is refused at compile time.
