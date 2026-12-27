# An undeclared variable is reported ahead of a later error

- `say $nope; BEGIN die "x"`, `say $nope; say 1 2` and `say $nope; foo(` report
  the variable `$nope`, as rakudo does, and not what is wrong behind it. So does
  a unit with a name declared twice behind the variable.
- A package has its name in a scope as a type has: `my \x = 1; package x { }`,
  `my \x = 1; class x::y { }` and `class x { }; package x { }` are
  redeclarations, in either order. In a nested scope the error points at the
  start of the scope: the name of the routine, the `->` or the `{`.
- `class A { } does;` is a "Missing required term after infix", `sub f(-> $x)` a
  "Missing block", `sub f($x, -> $y)` a "Malformed parameter" and `sub f(--> )` a
  "Malformed return value".
