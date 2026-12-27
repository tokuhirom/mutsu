# `f=3` writes to the container the routine `f` answers

With `sub f is rw { $x }`, `f=3`, `f+=3`, `f//=3` and `f++` now write to `$x`, as they do in
rakudo. `f=3` used to be refused, and the compound forms ran without any effect.

Assignments to `now`, `time`, `Inf`, `NaN` and `self` say which value is immutable. An operator
behind an undeclared name is reported as rakudo does: `f * 3` is "Two terms in a row", and
`f eq 3` lists `eq` with the undeclared routines.
