# `with my $y = ...` topicalizes the declared variable

`with my $y = 3 { $_ = 5 }` left `$y` at 3. The `with` lowering ran the
body under its hidden temp, which held a copy of the declaration's value.
A scalar declaration condition, bare or parenthesized, now counts as an
lvalue there. The condition still declares and initializes `$y` exactly once,
and the body's `given` topicalizes `$y` itself, as `given my $y = 3` already
did. Assigning, incrementing or `.=`-mutating `$_` writes the declared
variable, as in rakudo (#20093).
