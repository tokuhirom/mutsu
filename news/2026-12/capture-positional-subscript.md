# A Capture's slice and `*-1` subscripts read its positional arguments

`\(1, 2, 3)[*-1]`, `[1..2]`, `[*]` and `[0, 2]` now answer `3`, `(2 3)`,
`(1 2 3)` and `(1 3)`, as in raku. Only a single `Int` index read a
Capture's positional arguments before; every other subscript treated the
Capture as a one-element value, so `$c[*-1]` returned the Capture itself and
`$c[1..2]` died. Getopt::Advance's `CALL-ME(|c)` passes `c.[* - 1]` to a
callback's `@args` parameter, which failed its type check (#20525).
