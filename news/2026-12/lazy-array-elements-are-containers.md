# The elements a lazy array hands out are its containers

- With `my @v = lazy 1..4`, a write to an element of `@v.values`, `.Seq`, `.lazy`, `.map`, `.grep`, `.first`, `.kv`, `.pairs`, `.pairup`, `.rotor`, `.batch`, `.head`, `.skip`, `|@v` or `@v.values[2]` reaches `@v`. It was lost or refused. `@v>>++`, `@v.deepmap(*++)` and `for @v <-> $x, $y` write to it too. An array without an end stays lazy.
- `has @.v = lazy 1..4` makes a lazy Array. It held a `Seq`, whose elements could not be written.
- `@v.pairup` of a lazy array answered nothing. The value of a pair of `.pairup` is the element's container, for ordinary arrays too.
- Several threads can read the same lazy array: a loop in one of them could end early.
- `map(&f, @a)`, `grep`, `first`, `unique` and `flat(@a, 3)` read the elements
  of a lazy array. They answered an empty list, or the array as one element.
