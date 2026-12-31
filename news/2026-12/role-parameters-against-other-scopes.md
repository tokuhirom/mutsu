# A role's method no longer reads the calling class's variable for its parameter

With `role R[$k] { method h { $k } }`, `D.new.h` answered the `$k` of whichever class made the
call, if that class had a `my $k` in its body. It now always answers the parameter of the role.

Also fixed: the `where` of a `multi` method of a role, and a `constant` of the composing class, saw
the wrong one of two names in the same way, and `do { my Int $x where * > 3 = 2 }` did not check its
`where`.
