# `.CREATE` keeps a hash attribute's key and value types

An object allocated with `.CREATE` started every `%` attribute as a plain hash,
so `has %!adj{Mu}` stringified its keys and `has Int %.h` accepted any value,
unlike the same attribute after `.new`. The `CREATE` template now records the
declared value and key types, and each instance's fresh hash copies them, as
the `@` attributes already did. Algorithm::Dijkstra's graph, built with
`self.CREATE.add-edges(...)`, now tells the vertex `20` from the key `'20'`
(#22441).
