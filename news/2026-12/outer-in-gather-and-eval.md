# `OUTER::` works in a `gather` and in an `EVAL`

`$OUTER::x` in the body of a `gather`, in a `while` used as a term and in the
code of an `EVAL` counts the scopes the code is written in, and
`EVAL '$OUTER::OUTER::x = 5'` writes the variable it names. Before, the outer
scopes were not seen there and the result was `Nil` or another variable.

A `gather` in a method or sub reads the routine's own `my $x` when the class or
module around it has one of that name too.
