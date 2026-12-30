# Naming a variable in a method call no longer boxes it each time

`$o.m(a => $v)` and `$o.m(:$v)` built a shared container for `$v` on every
call, in case the method writes through its parameter. A call site that already
knows its method, and that the method only reads its parameters, now passes the
value. A variable of an enclosing scope (`my $w = 3; sub f { $o.m(a => $w) }`,
`C.new(a => $w)`) takes the same way as one of the calling routine.
