# A parse-time BEGIN may read $*CU and $*R

A top-level `BEGIN` of the program that read the compunit `$*CU` or the
resolver `$*R` waited for the BEGIN-time prologue, and so did every
compile-time effect after it (#20242). static::CLI-style analyses read
`$*CU` this way.

It now runs at parse time. `$*CU` then behaves as on rakudo. At BEGIN time
it is the compunit being built, with an empty statement list. Once the parse
ends, the same object holds the unit's statements, so a `BEGIN` that kept it
reads them from its CHECK-time code. Before, mutsu built `$*CU` from the
unit's whole source text, so a `BEGIN` already saw every statement of the
unit.

A parse-time `BEGIN` may also name a class of the RakuAST model
(`RakuAST::Var::Lexical`).
