# Writes to a variable after a block that hid it

A `my $x` in a block hides the outer `$x` for that block only. In some places
the outer variable changed anyway, or a later write to it was lost:

- after a loop whose body declares the name and a routine that uses it
  (`for 1, 2 { my $x = $_; sub h { $x } }; $x++`);
- in an `EVAL`: a block could write the caller's variable, and the next `EVAL`
  read the value from before the block;
- when an `EVAL` in an `EVAL` wrote the variable.
