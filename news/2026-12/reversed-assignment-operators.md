# `$x [R-]= 5` of an undefined variable does not warn

The reversed operators of an assignment start from the zero-argument value of
the operator, as `-=` does: `my $x; $x [R*]= 5` stores 5 instead of 0.
`[R/]=` and `[R%]=` have no such value and die.

In a method, `$.v [R-]= 5` and `$.v [mod]= 5` wrote nothing. They write through the accessor now, as `$.v R-= 5` and `$.v mod= 5` do; without `is rw` they answer the result and leave the attribute as it is.
