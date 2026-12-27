# `say foo { ... }` with `foo` declared further down

A block after the name of a routine is its argument, also when the call stands
in the argument list of another one and the routine is declared later:
`say foo { 2 }; sub foo(&b) { b() }` was a syntax error. A name that nothing
declares is reported as such (`my $x = foo { 2 }`: "Undeclared routine"), and
the arguments of a type are named without white space: `Hash[Int,Str]`.
