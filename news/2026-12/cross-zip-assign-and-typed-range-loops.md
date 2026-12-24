# `X=` and `Z=` assign each target; typed loops over a range check

`$x X= 3` sets `$x` to `3` (it became a list), `@a X= 3, 4` keeps the length of
`@a`, and `(@a, @b) X+= 1` assigns each array. On a hash these operators die
with `X::Assignment::RO`, as in Rakudo. `for 1..3 -> Str $i { }` refuses the
first item, and `-> Str() $i` coerces each. `say`, `put`, `note` and `warn` to a
user object in `$*OUT` or `$*ERR` end the text with its `nl-out`.
