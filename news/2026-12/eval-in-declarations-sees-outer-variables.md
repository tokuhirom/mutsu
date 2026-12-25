# `EVAL` in a class, role or signature uses the variables around the declaration

- An `EVAL` in the body of a class or role, in an attribute's default
  (`has $.x = EVAL q[$t]`), or in a method of a class that outlives its block
  finds the variables around the declaration and those of the class body, a
  `my &code` included (#23727, #24050).
- An `EVAL` in a parameter's default or `where` clause finds them too:
  `my $t = 5; sub f($x = EVAL q[$t]) { $x }` gave `(Any)`.
- A `BEGIN` in a role that an `EVAL`'d string declares writes the caller's
  variables instead of losing the write (#23736).
