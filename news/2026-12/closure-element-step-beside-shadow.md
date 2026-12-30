# `$f[0]++` in a closure reaches the enclosing `$f` after a block with its own

`my $f = [1]; my &d = { if 1 { my $f = 7 }; $f[0]++ }; d()` steps the element of
the outer `$f`. It took the variable of the `if` block instead, as `$f[0]:delete`,
a slice store and `$f ~~ s/a/b/` did (#25662).
