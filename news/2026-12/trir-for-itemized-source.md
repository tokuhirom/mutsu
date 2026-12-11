# A TRIR `for` over an itemized aggregate runs once

A `for` in a TRIR routine body (ADR-20992 B.2) now treats an itemized
aggregate as one item: `$[1, 2, 3]` held by a Pair, or a `$`-wrapped hash.
That is how the untyped loop (`value_to_list`) and rakudo treat it.

Before this, TRIR's `ForInit` saw a container or a `VarRef` as one item, but
iterated an itemized `Array`/`Hash` value through its `.iterator`. So
`for $pair.value { ... }` ran once per element on the second call of the
routine, when its TRIR chunk took over, and once in total on the first.
