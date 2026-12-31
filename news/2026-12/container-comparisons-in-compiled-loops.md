# Compiled loops keep `=:=`, `nqp::eqaddr` and joined nqp conditions

A routine that compares containers (`=:=`, `nqp::eqaddr`) is compiled to machine
code like any other; one such comparison used to keep the whole routine
interpreted. A condition that joins nqp comparisons with `&&` or `||` is typed as
one condition.

A routine that reads a variable of an enclosing block in a nested scope that
hides it (`for @_` inside a block, `OUTER::`) no longer slows every `my`
declaration of the program down.
