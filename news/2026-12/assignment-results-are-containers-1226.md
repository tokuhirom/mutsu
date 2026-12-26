- The result of `$o.a = v`, `@a[0, 1] = 3, 4` and `%h<a b> = 3, 4` is what was assigned to, not the value: `my $l = (($c.v = 3), 5)` sees a later write of `$c.v`, `($c.v = 3)++` works, and `f($c.v = 3)` can hand it to an `is rw` parameter (#24506).
- A block matched against a variable that it writes (`$x ~~ { $x = 2; $_ == 2 }`) sees the new value in `$_` (#24506).
- A slice that a routine returns, or is given, holds the elements' containers: `sub l { @a[0, 1] }; l() = 3, 4` assigns to `@a` (#23611).
- `$v := %h<a>; given $v { $_ = 4 }` makes the entry (#24536).

A named argument is the container its value answers, too: `f(a => ($x = 3), b => ($x = 7))` passes 7 twice, and `($o.v = 3)`, `(@a[0] = 3)` or `($x)` can be passed to a named `is rw` parameter.
