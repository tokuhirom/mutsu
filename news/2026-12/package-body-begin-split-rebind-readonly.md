# `$p := 7` in a package body with a `BEGIN` makes `$p` readonly again

`package P { my $p = 1; BEGIN { 1 }; $p := 7; $p = 2; say $p }` printed `2`,
where rakudo dies with `Cannot assign to an immutable value`. A `BEGIN` splits
the body, and its run-time part binds the body's lexicals through the package
store. The rebind there seated a readonly binding cell for the immutable 7 and
then recorded the cell as decided writable, which let the assignment through.
A readonly binding cell now keeps its own kind (#22110). The same holds in a
`class` body.
