# A scope variable takes its static value when it is first touched

A scalar that a nested `BEGIN` gave a static cell, and that has no initializer,
now takes the cell's value when its scope first touches it rather than when the
scope is entered, as rakudo does (ADR-21236). So a closure made in a `BEGIN`
that writes the variable after the scope is entered, but before the scope reads
it, is seen: `my $w; BEGIN { $c = { $w = 5 } }; $c(); say $w` prints `5`. A
read, a write, a bind, an `is rw` argument, a run-time closure's access,
`MY::` and `EVAL` all count as touches, and a loop takes the value again on
every iteration.

An `@`/`%` the closure pushes into is now the same Array or Hash that every
entry of the scope binds, instead of a copy taken when the `BEGIN`'s value was
replayed (`$c()` and `@w` no longer disagree). A `state` variable a `BEGIN`'s
closure reaches gets its own static cell, so the closure no longer writes the
live state variable.
