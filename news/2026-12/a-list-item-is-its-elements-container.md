# An item of a cut list is the element's container

`@a.skip(1).head = 9`, `.head`, `.tail` and `.first` of `.reverse`, `.rotate`,
`.grep` and the like, `for @a X 5 -> ($x is rw, $y)`, `.duckmap`, and the inner
lists of `.rotor` and `.batch` now hand out the containers of the array's
elements, so a write to an item reaches the array (#23183).

A sub or method that returns a `$` variable or parameter holding a list returns
one item on every call. From the second call on it returned the bare list, so
`my @v = f()` got the list's elements (#23829).
