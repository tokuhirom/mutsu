# A wrong literal for an enum variable and an impossible `multi` call are found at compile time

`enum Col <Red>; my Col $c = 5` is now refused before the program runs, as in
Rakudo, also in a branch that is never taken. The same holds for a variable of
a class with a numeric parent (`class MI is Int`), of a role that does `Real`,
and of the core types `Order`, `Duration`, `Instant`, `IntStr` and `Rational`.
Until now this check knew only the plain numeric types.

A call that no candidate of a `multi` can take (`Calling m(Str) will never
work with any of these multi signatures`) is now also found at compile time
when the candidates are `is export` or `is default`, and when the program
mentions the routine as `&m`.
