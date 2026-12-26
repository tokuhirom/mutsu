# `@a[1..2, 4] = 7, 8, 9`

A range among the indices of a slice assignment names its positions. It died with "Index out
of bounds", or assigned to the wrong elements one level down (`@a[0][0..1, 2] = ...`). With
too few values for nested indices, the remaining elements become `(Any)`, not `Nil`.

Reading `@a[$range, 4]` with a range held by a `$` counts it, as `@a[$range]` does.
