# A sigilless name in a `for` sub-signature is a term of the whole body

`for (1, 2), (3, 4) -> (\typ, $f) { say "{typ}$f" }` died with an undeclared
`typ`, because the name was known only at the top level of the loop body. It is
now a term in nested blocks, closures and interpolated strings too (#23564).
