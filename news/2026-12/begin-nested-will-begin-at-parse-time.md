# A nested `will begin` runs at parse time

A `will begin` trait on a variable declared in a block or a routine of the program
(`{ my $b will begin { ... } }`) now runs when the parser reaches it, as on rakudo, instead of in
the BEGIN-time prologue (ADR-20414, #20166). Its topic is the variable's parse-time copy, as for
a nested `BEGIN`. Its replay no longer carries the block value its run gave, so the declaration
is no prologue effect, and later `BEGIN`s of the unit run at parse time too.

The containers the loader binds for a parse-time `BEGIN` now carry their variable's name, so
`$_.VAR.name` in a `will begin` is `$x`, not `$_`. An array's name is still wrong at parse time
(#20883).

`roast/S04-declarations/will.t` and `t/control/begin-nested-will-begin-initializer.t` no longer
keep a `BEGIN` in the prologue.
