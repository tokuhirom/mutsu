# A `map`/`grep`/`first` block that declares a `sub` keeps its own routine

A `map` block that declared a named `sub` ran on the batched inline loop,
which compiled the block as a top-level chunk. A `sub top` in the block died
with "Redeclaration of routine 'top'" when the unit had a `sub top`, and a
sub that escaped the block lost its sibling routine (`Unknown function`) or
called the last element's copy. Such a block now runs once per element
through the ordinary call path, as calling the block directly does, for
`map`, `grep` and `first`. Closes #22081.
