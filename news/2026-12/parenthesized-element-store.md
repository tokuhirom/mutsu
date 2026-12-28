# `($o<k>) = v` and `$o<k> += v` write what `AT-KEY` answers

On a class that serves its own subscripts, only `$o<k> = v` calls `ASSIGN-KEY`.
`($o<k>) = v`, `($o<k>, $y) = 1, 2`, an array slice `@a[0, 1] = 1, 2` and
`$o<k> += v` ask `AT-KEY` or `AT-POS` for the element and assign to the
container it returns, as in Rakudo. A class that inherits from `Hash` or `Array`
used to get an `ASSIGN-KEY` or `ASSIGN-POS` call for these.

`$o<k> += v`, `$o<k> //= v` and their kin now call the accessor once instead of
once for the read and once for the write.
