# `(my $x = ... for LIST)` keeps its modifier through RakuAST

A parenthesized declaration with a statement modifier lost the modifier when the code ran
from its RakuAST tree: `EVAL q[my @r = (my $x = $_ for 1..3)].AST` ran the declaration
once. `for`, `while`, `given`, `if` and `unless` now apply as in the source.
