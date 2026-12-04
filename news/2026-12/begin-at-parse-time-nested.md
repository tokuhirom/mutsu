# A BEGIN nested in a routine runs at parse time

A `BEGIN` of the program nested in a routine, a block or a method
(`sub f { BEGIN @log.push(1) }`) always waited for the BEGIN-time prologue.
It was also a prologue effect, so every `BEGIN` and `use` after it waited too.
The measurement for #20166 found it to be the most common reason a top-level
`BEGIN` stayed in the prologue.

Now such a `BEGIN` runs when the parser reaches it, as on rakudo, when it
reaches only core names and the unit's own variables that no enclosing scope
shadows. It runs through their unit-pad containers (ADR-20166). What it did
is visible to later `BEGIN`s and to the unit. A nested `BEGIN` that ends its
block is still the block's value.

A `BEGIN` reading a parameter or a variable of the enclosing routine stays
in the prologue, as before. An effect in a nested scope, such as a
`will begin` trait, now holds back a later `BEGIN` of the same statement, so
their order stays rakudo's.
