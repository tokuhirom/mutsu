# A Seq keeps its identity through a method call

With `my $t = (1, 2, 3).Seq`, `$t.self === $t` and `$t.Seq === $t` are `True`.
`===`, `unique` and `cas` compare the sequence itself; before, holding it in a
scalar made it a different one. The `List` that `.cache` returns has its own
`.WHICH`.
