# The warning about an uninitialized `$_` names it in a block with parameters

`{ $^a + $_ }(1)` and `-> $a { $a + $_ }` read the `$_` around the block, and
the warning says so: "Use of uninitialized value $_ of type Any in numeric
context". The name was missing.
