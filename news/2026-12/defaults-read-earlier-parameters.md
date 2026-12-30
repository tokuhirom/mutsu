# A parameter's default reads only the parameters before it

`sub f($b = $a, $a = 1) { }` was accepted, and `$b` silently became `Any`. It is
now refused at compile time as in Rakudo: "Variable '$a' is not declared", or,
when an enclosing scope has an `$a`, "Lexical symbol '$a' is already bound to an
outer symbol". The same goes for `where` clauses, array shapes, pointy blocks,
methods, tokens and roles (#25534).

A `where` block that reads an enclosing variable, `sub f($x where { $x == $y },
$y)` with a `$y` around it, is no longer refused.
