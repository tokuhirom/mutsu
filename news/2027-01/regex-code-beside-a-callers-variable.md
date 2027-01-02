# Code in a stored regex or a grammar leaves the caller's variables alone

`my $n = 0; grammar G { token TOP { x { $n++ } } }; sub f($n) { G.parse("x") }`
died, because the code of the token took the parameter of `f` for the variable
it writes. In an `EVAL`, such code also replaced a variable of the same name of
the routine that runs the match.
