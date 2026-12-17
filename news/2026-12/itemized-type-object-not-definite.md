# An itemized type object is no longer DEFINITE

`Any.item.DEFINITE` (and `.DEFINITE` on any itemized type object, such as an
unset variable passed through `.item`) answered True, so code that tells type
objects from values with `!$v.DEFINITE` took the itemized one for a value.
Red's cross product of a query with `[Any, 2]` died with
`Unsupported projection value: Any` (#22449).
