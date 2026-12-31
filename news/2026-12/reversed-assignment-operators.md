# `$x [R-]= 5` of an undefined variable does not warn

The reversed operators of an assignment start from the zero-argument value of
the operator, as `-=` does: `my $x; $x [R*]= 5` stores 5 instead of 0.
`[R/]=` and `[R%]=` have no such value and die.
