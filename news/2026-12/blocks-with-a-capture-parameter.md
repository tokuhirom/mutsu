# Blocks with a `|c` parameter are called faster

`-> |c { ... }` took the full call frame, because its Capture holds the
containers of the arguments. The light closure call now packs it from what the
call site knows about its arguments, with the rules a sub's `|c` already used.
A block that only computes with the elements (`.map(-> |c { c[0] + 1 })`) is
handed the values.

A routine such a block calls no longer finds the parameter through
`CALLERS::<c>`, as in Rakudo.
