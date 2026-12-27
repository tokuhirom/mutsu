# Each parameter of a `for` over several items follows its own trait

`for @a -> $x, $y is rw { $x = 5 }` refuses the write to the plain `$x`; it
wrote the array. `$x is rw` beside `$y is copy` writes the array; the write was
lost. A term or `is rw` parameter before `*@rest` works, and such a loop over
`@a.kv` no longer changes `@a`. `$x is raw` refuses to write an item that is a
plain value.

An array, `.join` or `.sum` that reads a `gather` keeps the value a variable
had when `take-rw` handed it over.
