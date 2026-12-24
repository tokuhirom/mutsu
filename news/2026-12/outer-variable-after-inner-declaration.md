# An enclosing variable survives a nested block that declares the same name

After a nested block declared `my $x`, the rest of a routine or closure lost its writes to an enclosing `$x` unless they were plain assignments: `$x++`, `$x += 1`, `@x.push(...)`, `%x<k> = v` and an `is rw` argument changed nothing (#23440). A block ending in `my $x = 3` even overwrote the enclosing `$x`. The parameter of `if`, `elsif` and `repeat` hid the enclosing variable after the statement and in its `else` (#23436). Each declaration now ends with its own block.

The same holds for a loop around such a block (`for ^2 { $x++; { my $x = 9 } }`
left `$x` at 1), for a `while`/`until`/`loop` header whose body declares the
name, for an `if` branch with a `LEAVE` or `ENTER`, and for the bodies of
`gather`, `map`, `grep` and `first`.
