# An element of a captured, still empty variable can be bound and written

`my $s; my $c = { my $r := $s<a>; $r = 1 }; $c()` leaves `{a => 1}` in `$s`.
The same goes for `given`, `without`, `for` and an `is rw` argument inside a
closure or a routine that captured `$s`. Before, the write was lost (#23307).
