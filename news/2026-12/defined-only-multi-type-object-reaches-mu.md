# A type object reaches `Mu.Str`, `.Numeric` and `.Int` when its class has only `:D` candidates

A class that declares `Str`, `Numeric` or `Int` only as `:D` multis, such as
`multi method Str(::?CLASS:D:)`, died with "Cannot resolve caller
Str(D:U: )" when the method was called on the type object. Rakudo answers
`Mu`'s candidate there, so `D.Str` is the empty string with the
uninitialized-value warning and `D.Numeric` is 0 with its warning.

The no-match already handed the call to the built-in, but the built-in's
dispatch tried the class's own candidates again. It now skips them for that
receiver (#21583).
