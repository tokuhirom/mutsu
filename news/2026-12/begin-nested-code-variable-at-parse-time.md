# A nested `BEGIN my &f = ...` runs at parse time

A bare `BEGIN` that declares a code variable in a block or a routine
(`{ BEGIN my &f = { $_ * 2 }; f(3) }`) now runs when the parser reaches it,
as a nested `BEGIN my $x = ...` already did (ADR-20414). Its replay holds the
routine as a `RakuAST::Literal`, which the RakuAST frontend now builds for a
code value as rakudo's `RakuAST::Literal.from-value` does.

A nested declaring `BEGIN` whose closure captures a unit variable stays in
the prologue. Its replay is only the declaration, which does not bind that
variable to the container the closure captured.
