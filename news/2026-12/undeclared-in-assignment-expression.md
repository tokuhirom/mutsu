# An assignment inside an expression needs a declared variable

`say $w = 2`, `if $w = 2 { }` and `my $z = $w = 2` without a `my $w` are
refused at compile time with "Variable '$w' is not declared", as the statement
`$w = 2` was already.
