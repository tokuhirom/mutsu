# Elements of typed scalars, and list methods of container subclasses

- The holes of an array in a `my Array $a` are `Any`, not `Array`.
- `@o[0] .= push(3)` leaves the element an item; so does the value of an
  assignment to a sigilless array that a scalar holds.
- `@a[0]{*} = 7` is refused, as `%h{*} = 7` is.
- `%bag.values».++` writes the weights of a `BagHash`, `MixHash` or `SetHash`.
- `.head`, `.reverse`, `.eager`, `.pairup` and other list methods of an object
  of a class derived from `Hash` read its pairs, and `.deepmap` and `.duckmap`
  answer an object of the class.
- `1 ... $o` ends where `$o` is an object of a class derived from `Array` or
  `List`; it ran on without an end.
- `.first`, `.min`, `.sort` and others of an `is Int` or `is Str` object answer
  the object, not the number or text it holds.
