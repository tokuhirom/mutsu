# A closure in a `Str.AST` unit's `BEGIN` writes the caller's scalar

`.AST` runs a `Str.AST` unit's top-level `BEGIN` at parse time (ADR-18342
D1). A variable of the calling frame that lives only in a local slot is
published under its name for that run. The value was published bare, so a
closure the `BEGIN` made captured a snapshot. Its writes to the caller's
scalar were lost, whether the closure ran during the run or was called later:
`my $z; Q|BEGIN { my $c = { $z = 7 }; $c() }; 1|.AST; say $z` printed
`(Any)` where rakudo prints `7`.

The run now boxes such a scalar into a shared cell first, in the slot and the
env alike, as the frame does for any captured-and-mutated lexical. Every
closure of the run shares that one cell with the caller (#20960).
