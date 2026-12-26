# An attribute default of the wrong type is a compile error

`has Int $.a = "x"` was refused only when the class was declared at run time,
so a program printed what came before it, and a class in a branch that never
ran was not refused at all. As in Rakudo, the default is now judged while the
program is compiled, and the error points at the attribute:

    Can never assign default value "Str" to attribute '$!a', it expects: "Int"

Judged are strings (interpolated ones too), numbers, core types and the types
the program itself declares. `has Str $.a = pi` and `has UInt $.a = "x"` are no
longer refused at the declaration, as Rakudo leaves both to construction.

The root stash and `LEXICAL::` now reach the names of the setting: `::<Int>` is
`(Int)`, `::<&say>` the routine, and `::<Str Int>` a slice.
