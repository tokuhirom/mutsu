# A method's `is rw` parameter refuses a read-only `for` topic with CATCH too

`for 1..3 { $obj.m($_); CATCH { ... } }` with `method m($x is rw)` now dies
with `X::Parameter::RW` on each call, as it does without the `CATCH` and for
a sub. Before, the method bound the read-only topic as a writable container
and its assignment landed in it (#22641).
