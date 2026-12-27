# Sorting an array no longer slows down what comes after it

`$k = @a.sort` and `$k = @a.reverse` keep the elements' own containers, so that
a write to an item reaches the array. From then on `@a.max` and `@a.min` took a
general path about ten times slower than before the sort. They now read through
the containers.

`.sort` and `.reverse` stored in a scalar, and `sort(@a)` and `reverse(@a)`,
are made from the array directly instead of from a lazy list of its containers.
`max(@a)` and `min(@a)` cost about what `@a.max` costs, and comparing two
integers or two strings skips the checks that only other types need.
