# An own operator that takes no such operand says so

`multi prefix:<kk>(Str $x) {…}; kk 5` died with "Unknown prefix operator: kk",
and a postfix with "Bogus postfix". Both now raise `X::Multi::NoMatch` with the
list of candidates, as an infix did. A literal operand that an `only` operator
refuses is reported by the parameter's type check, and a multi called without
arguments through its code object reads `f(...)` in the message, as in Rakudo.
