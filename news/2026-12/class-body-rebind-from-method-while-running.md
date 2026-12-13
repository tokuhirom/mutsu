# A method's rebind of a running class body's lexical reaches the body

`class A { my $b := 42; method t { $b := 7 }; A.t; say $b }` printed `42`:
the class body was still running, so the rebind went through the method's
own env, which replaced the method's copy of the binding while the body's
frame kept the old cell.

A `:=` of an outer lexical the running code captured (not one of its own
locals) whose cell came from a bind — a binding cell, or the cell a `:=` of
an immutable value seats — now seats the new binding in that shared cell, so
the declaring frame's later reads see it. A name bound to the old value
(`my $y := $x`) keeps it, as in rakudo (#21494).
