# A subscript of several dimensions reads the lazy array it walks

`@a[2; 0]` of `my @a = lazy [1, 2], [3, 4], [5, 6]` answered `(Any)`, and
`@a[1; 0] = 9` put a new row in front of the unread ones. Reads, stores, binds,
`:exists`, `:kv`, `:delete` and the other adverbs now read each array as far as the
indices ask, and a lazy list among the indices (`@a[(lazy 0..1); 0]`) is read as a
whole. `@a[*; 0]` and `@a[*-1; 0]` of a lazy array die with `X::Cannot::Lazy`, as in
Rakudo (#25967).

For any array:

- `@a[0..1; 0] := 9` replaced the row `@a[0]`. It now dies with
  `Cannot bind to Array slice`, and `@a[0..1][0] := 9` is refused too.
- `$_ = 9 for @a[*; 0]` and `f(@a[1; 0])` with a raw parameter wrote into a row
  that is a `List`. Its elements are values, and the store is refused.
