# A role mixed into a value no longer hides the value

`-$x` was wrong for an allomorph with a fraction: a script with
`sub MAIN($x) { say -$x }` printed `-1` for the argument `1.5`. It now prints
`-1.5`.

A number with a role mixed in (`1.5 but R`) now computes as the number in
`sqrt`, `floor`, `round`, `exp`, sequences, ranges and subscripts, and a list,
range or hash with a role now gives its elements to `head`, `map`, `sort`,
`classify`, hyper operators, open slices, `:kv` and `~~`.
`(1, 2, 3).head(<2>)` and `.batch(<2>)`, whose count is an allomorph, work too.
