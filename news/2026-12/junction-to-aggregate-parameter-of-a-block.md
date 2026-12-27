# A block with an `@`, `%` or `&` parameter threads over a Junction

`given any([1], [2]) -> @row { … }`, `with`, and a call such as
`(-> @row { @row.elems })(any([1], [2]))` now run the block once for each value
of the Junction. They failed with a type check error before.
