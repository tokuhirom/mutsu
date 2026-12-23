# `Str.AST` reports undeclared names, and an undeclared postfix does not compile

`'nosuch(1)'.AST` answered a tree. rakudo compiles the string, so a routine, term, type or variable that nothing
declares is an error there. `.AST` now makes the checks `EVAL` makes, against the scope it is called in, and prints
the worries of the string (`Useless use of 1+2 in sink context`).

A symbol glued after a term was taken for a postfix operator whether or not one was declared, and refused when it ran:
`say 'ran'; 3§` printed `ran` first. It is now a compile error, with rakudo's exceptions: `Bogus postfix`,
`Negation metaoperator not followed by valid infix` (`3! + 1`) and `Malformed postfix call` (`3.!`). A user-declared
infix glued to its left operand (`3§ 4`) parses.

`$code.EVAL` and `$code.AST` see a variable the surrounding scope declares further down, as `EVAL $code` did, and
`GLOBALish` and the package `A` of a `class A::B` are declared names in an `EVAL`.
