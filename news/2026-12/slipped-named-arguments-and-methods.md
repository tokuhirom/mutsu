# Method calls and named arguments passed on with `|` are faster

`$obj.m(|@a)` now finds the method the way `$obj.m(1, 2)` does, and a sub
called with named arguments from a hash or a capture, `f(1, |%h)`, binds them on
the same path as `f(1, k => 2)`. Both used to look the routine up again on every
call.
