# CORE's subscript assignment beats a user candidate with a capture

`$o[1] = 5` with a user `multi sub postcircumfix:<[ ]>(B:D \c, $pos, |cap)` and
no user `proto` now assigns through `ASSIGN-POS`, as in rakudo. CORE's
assignment candidates take part in the same dispatch and outrank a candidate
with a capture or a slurpy. Before, the user candidate ran twice. A user
`proto` (the Array::Rounded idiom) still gives the user candidates the
assignment, and a candidate of three plain positionals still wins without one
(#21815).
