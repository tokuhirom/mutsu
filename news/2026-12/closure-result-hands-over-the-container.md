# The result of a closure is the variable's container

`my $q := g()` and `g() = 9` now reach the variable that the block `&g` ends with, in more cases:

- a variable or an `is copy` parameter of the routine that made the block (#24112), while a read-only
  parameter still refuses the write;
- a last statement in parentheses, in `?? !!`, `//`, `||` or `&&`, or in `do { … }` and `try { … }`:
  `{ ($_) }`, `{ $_ ?? $_ !! 0 }` (#24129);
- `-> { $_ }` made inside `given $x { … }` in a routine, which used to write a copy;
- a variable that holds an array: `c($v) = 7` replaces the array instead of filling it.

`{ $_ }(5) = 7` dies, because there is no container to write to.

A name bound to a typed topic checks the type (#24130): with `Int $_ is copy`, both `my $k := $_; $k = 'x'`
and `given $_ { $_ = 'x' }` die.
