# `do given` with `when` clauses runs as jumps

The statement `given` already ran its clauses as plain jumps. A `given` whose
value is used (`my $r = do given $x { when ... }`, a `do given` at the end of a
routine, one inside an expression) still set up a block for each run. It now
compiles to the same jumps.

An `is rw` routine that ends in a `do given` hands out the container its clause
answers, so it can be assigned to.
