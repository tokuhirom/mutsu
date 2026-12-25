# A closure before a block's first `@_` takes its own arguments

`if 5 { my &f = { @_ }; say f(3), @_ }` prints `[3][5]` now, as in Rakudo. mutsu
gave the closure the `@_` of the `if` block, although that block reads it only
later. The same holds for `for`, `given`, `while` and the other blocks, for
`sub { @_ }` and `sub f { @_ }`, and for `%_`.
