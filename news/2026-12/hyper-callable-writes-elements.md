# `@a>>.&f` hands `f` the elements themselves

`@a>>.&{ $_++ }`, `@a>>.&f` with an `is rw` or term parameter, and the same on a
hash, a slice or a nested array write the elements. A `List` of values and a
`Map` refuse the write. A shaped array of two dimensions stays one after
`@a>>.&{ ... }`. A variable bound to `substr-rw` reads as many characters as
the window had when it was made.
