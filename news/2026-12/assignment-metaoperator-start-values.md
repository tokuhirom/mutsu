# Assignment metaoperators start an undefined target from the operator's identity

`@a X*= 5`, `@a »*=» 5` and `%h<a b> X*= 5` now treat an undefined or missing
element the way `$x *= 5` does: it starts from the operator's value for no
arguments (`1` for `*`), so the element becomes `5` and not `0`. A hyper
assignment to a list, `($a, $b) »*=» 3`, does the same.

`(my $c := $b)++` moves `$b`, literal parameters take traits and `where`
(`sub f(1 is copy) { }`), and a typed slurpy (`-> Int *@a { }`) is reported as
`X::Parameter::TypedSlurpy` in every kind of block.
