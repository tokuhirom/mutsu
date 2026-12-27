# Errors at `BEGIN` time point at the `BEGIN` or the `constant`

An exception that leaves a `BEGIN`, a `CHECK` or the initializer of a
`constant` is shown at that word instead of at the start of its line. A
`constant` that reads a routine there is none of (`constant x = &foo`) reports
`X::Comp::BeginTime`, and a `BEGIN` that does so no longer runs its first
statements before it is refused.

`++$x++` names both operators ("Operators '++' and '++' are non-associative and
require parentheses"), `++$x²` is refused while parsing, and the error of
`1. Str` points behind the decimal point.

These errors also name the right line: `constant x = die "a"`, `BEGIN die "a"`
and `CHECK die "a"` were reported at line 1 wherever they stood.
