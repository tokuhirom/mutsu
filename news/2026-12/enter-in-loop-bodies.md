# `ENTER my $t = ...` in a loop body

`for 1..3 { ENTER my $t = $_; print $t }` prints `123`: the body sees the
variable an `ENTER` declares, in every kind of loop. `FIRST my $t = ...` sets
the variable in the first iteration only, and `NEXT my $t = ...` no longer
carries a value into the next iteration.

A `return` in an `ENTER` or `PRE` of a routine's own body dies with "Attempt to
return outside of any Routine" as in Rakudo; it used to return from the routine.
