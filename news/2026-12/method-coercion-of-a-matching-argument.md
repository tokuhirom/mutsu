# A coercing parameter costs nothing when the argument already has the type

`method m(Str() $x)` called with a `Str` (and likewise `Int()`, `Num()`,
`Rat()`, `Bool()`, `Real()`, `Numeric()`) no longer goes through the general
argument binder, and neither does a sub's `Str:D() $x`. An argument that has to
be converted is converted as before.
