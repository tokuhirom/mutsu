# Hypers keep the type of nested arrays, and `-«` walks nested hashes

`@a>>.succ`, `@a>>++`, `@a>>.&f` and `-«@a` answered a plain Array for an
`Array[Int]` or a native array inside `@a`. They now answer an array of the same
type when it takes the results, and a List otherwise, as they already did for
`@a` itself. The leaves of a nested shaped array come back as one List.

A prefix hyper took a hash inside a list for a single value: `-«[1, {a => 1}]`
was `[-1, -1]`, and is `[-1, {a => -1}]` now.
