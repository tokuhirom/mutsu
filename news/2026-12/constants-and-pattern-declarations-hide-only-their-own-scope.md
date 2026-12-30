# A `constant` or a pattern's `my` no longer changes the variable it hides

- A `constant` in an inner block, a loop, a branch or the code of a pattern leaves an enclosing variable of the same name alone: `my $q = 90; { my $f = { $q }; constant $q = 5 }; say $q` says 90. This holds for arrays and hashes too.
- A closure ahead of a `constant` with a literal value means that constant.
- A `state` variable of a branch or a loop is the one its closure steps, not a copy.
- `:my \nn = 5` in a pattern gives a term that code of the pattern can step.
- `$!x++` on an attribute checks its type and `where` clause.
- `($h<k> := @b[0]) = 6` assigns through the bound element when `$h` holds a hash or an array; it was refused as immutable.
