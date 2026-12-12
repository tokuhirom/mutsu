# A typed array nested in another aggregate keeps its type in `.raku`

`my Int @t = 1, 2; (@t, 1).raku` rendered `([1, 2], 1)`: the element renderer
of the enclosing aggregate formatted a nested `Array[Int]` as a plain array
(#20676). The `.raku` leaf walk now treats a typed `Array`/`Hash` inside the
aggregate being rendered as a leaf and renders it through the typed-container
rendering, so `(Array[Int].new(1, 2), 1)`, `[Array[Int].new(1, 2),]`,
`:k(Array[Int].new(1, 2))` and `((my Int % = :a(1)), 1)` match rakudo, and
`is-deeply` diagnostics show a typed array with its type.
