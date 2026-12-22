# `cmp` on two `Match` objects compares what they matched

`$0 cmp $1` answered `Same` for any two captures, so `.sort(&infix:<cmp>)` left
them unsorted. A `Match` now compares by its string, as in Rakudo. `before` and
`after` go through the same comparison, which also makes them compare lists
element by element.
