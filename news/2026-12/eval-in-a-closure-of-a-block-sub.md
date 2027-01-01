# An `EVAL` in a closure sees the variables of the block around its routine

In `class A { { my $z = 2; our sub f { { EVAL q[$z] }() } } }`, the closure's
`EVAL` read a `$z` of the class or the file, or found none. It now means the
variable of the block, in an `our sub` and in a method, and a write reaches
that variable only. A block that the file hands to such a sub keeps its own
variables in an `EVAL`.

An `our proto` of a block in the mainline, or of an `EVAL`, is found after the
block has ended: `&OUR::f`, `OUR::<&f>`, `GLOBAL::f(1)` (#25850).

Two things that the previous change to `state` broke work again: a `my multi`
with a `state` variable can be called through another `my sub` from a closure,
and a `once` in a `my sub` runs once when `start` blocks call that sub.
