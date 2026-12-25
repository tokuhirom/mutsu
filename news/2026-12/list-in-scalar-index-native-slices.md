# An Array in a `$` is one index everywhere, and native slices stay native

- `my $l = [3, 1]; @a[$l] = 9` stores into `@a[2]`, as `@a[$l]` reads it; `:exists`, `:delete`, `++` and `:=` agree. They used to take the array as a slice.
- `my $s = @a[^2]` of a native array is a native array, with elements of its own.
- `++` and `--` of a `num32` element, attribute or topic round to single precision.
- `@a.AT-POS(|$indices)` as an argument, `.target` of `Inf.Int`'s exception and `circumfix:<[ ]>(@a)` answer as in Rakudo.
- `import M` of a module in the same file binds its exported arrays and hashes.
