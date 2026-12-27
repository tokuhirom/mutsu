# Typed, shaped and buffer-backed arrays answer as rakudo's do

About 9,000 one-line programs over `my int @a`, `my @a[2;3]`, `my Int @a[3]` and
`my @a := Buf.new(...)` were compared with rakudo.

- `.hash`, `my %h = @a`, `my ($x, $y) = @a`, `.deepmap`, `.Supply`, `.append(@a)`
  and hyper operators read a multi-dimensional array by its leaves, not its rows.
- `for @a { $_ *= 2 }` writes into a multi-dimensional array, and into a `Buf`
  bound to an `@` variable.
- An index outside the shape and a wrong number of indices are refused by
  stores, `:delete`, `:=` and `.AT-POS` too.
- `my uint8 @a = 255; @a>>++` stores 0; it used to store 256.
- `.reverse` and `.rotate` of `my int @a[3]` keep the type and the shape.
- `$buf[1;0]` is the element, and `.Supply` of a buffer gives its elements.
- The key of a pair that `.pairup` makes no longer changes with the variable it
  was read from.
