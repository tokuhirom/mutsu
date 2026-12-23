# `@x is copy` and `%h is copy` own an Array or a Hash for every argument

A `Range`, `Seq`, `Buf`, `Bag`, `Set` or user `Iterable` passed to an
`@x is copy` or `%h is copy` parameter was bound as it is, so `@x.push(1)` died
with "Cannot call 'push' on an immutable 'Range'". The parameter now owns what
`my @x = argument` would, for subs, methods, blocks and `for` loops, positional,
named and defaulted (#23229). An endless `Range` stays lazy.

A renamed (`:f(:@x)`) or destructured (`(%h, $y)`) parameter now also takes any
Positional or Associative, not only an Array or a Hash.
