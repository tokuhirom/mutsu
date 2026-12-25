# An EVAL after a block does not know the block's names

`{ my $v = 10; EVAL '1' }; EVAL '$v'` answered an undefined value: once an `EVAL` had run in a
block, later ones in the same routine accepted the names the block had declared. Each `EVAL` now
sees the names in scope at its own call, and this one dies with `X::Undeclared` (#23883).
