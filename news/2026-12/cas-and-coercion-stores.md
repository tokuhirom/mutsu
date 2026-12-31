# `cas` with a block works on any container, and coercion types on every store

`cas($obj.value, { $_ + 1 })`, `cas(@a[0][1], { ... })`, `cas(@a[1;0], { ... })`
and `cas($h<a>[1], { ... })` update the container they name. They died with
"Unknown function: cas".

A variable of a coercion type that builds a list holds it as one item after
every assignment: after `my Array() $x = (1, 2); $x = "6"`, `my @b = $x` has one
element. `$x++` on `my Even() $x` (a coercion to a subset) refuses a value
outside the subset, as an assignment does.
