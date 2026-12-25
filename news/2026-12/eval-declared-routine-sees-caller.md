# A `sub` or method declared in an `EVAL` sees the variables around the `EVAL`

`my &g = { my $x = 5; EVAL q[sub m { $x }; m] }; g()` gave `(Any)`, or an outer
`$x`, when the closure was called from the program's top level, and a write was
lost (#24184). The routine now closes over the variable where it is declared.

The same goes for a sub of a package the text declares, when a closure runs
the `EVAL` (#24242).
