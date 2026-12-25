# `Randthen`, `[Z//]`, `++«`, `Range.new` and `Pair.new`

- `5 Randthen Int` is `Empty`, as `Int andthen 5` is.
- `[Z//]` and `[X//]` run an element of a literal right list only where the left
  one is undefined.
- `++«@a` steps a nested array where it is stored, so other holders see it.
- `Range.new(1, 5, :excludes-max) eqv (1..^5)`.
- `Pair.new($k, 5)` keeps the key without its container, as `$k => 5` does.
- Any whitespace, a line break included, may stand before an adverb of a quote.
