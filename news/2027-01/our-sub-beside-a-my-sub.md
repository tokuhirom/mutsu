# An `our sub` of a block beside a `my sub` of the same name

`sub q { 1 }; { our sub q { 2 } }` died at run time with "Redeclaration of
routine 'q'". The two are different symbols: `q()` after the block calls the
lexical one, `&OUR::q()` the one of the package. The same holds in a class or
module body, in a routine, a loop and an `EVAL`, and beside a `multi` or a
`my &q` (#26012).
