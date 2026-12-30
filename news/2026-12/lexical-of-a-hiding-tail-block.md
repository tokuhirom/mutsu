# A `my` in the last block of a block no longer leaks into later blocks

`my $s = 3; given 5 { { my $s = 1 } }; { my $s = 4 }; say $s` printed 1. A bare
block that ends a `given`, `with`, `when` or `do` body now takes its own
variables back when it ends, so the outer `$s` stays 3. `EVAL` after such a
block also sees the outer variable.
