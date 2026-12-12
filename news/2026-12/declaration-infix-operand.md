# An infix after an uninitialized declaration parses at statement level

`my $x // 5`, `my $s ?? 1 !! 2` and `my $*dynvar //* 42` treat the declared variable as the left operand. Inside parentheses mutsu already parsed them so, but as a statement the declaration parser stopped after `my $x` and left the operator over, which failed to compile. A declaration with no initializer that is followed by a symbolic infix now leaves the statement to the expression parser. A leftward feed (`my @a <== ...`) is still a declaration.

Operator::DynvarOr's `infix:<//*>` is written exactly this way. Its `t/01-basic.t` now passes, as on rakudo (#21254).
