# A type object reaches `Mu`'s method when its class has only `:D` candidates

A class that declares a `Mu` method only as `:D` multis, such as
`multi method perl(::?CLASS:D:)` or `multi method Str(::?CLASS:D:)`, died with
"Cannot resolve caller perl(Duo:U: )" when the method was called on the type
object. Rakudo answers `Mu`'s candidate there, so `Duo.perl` is `Duo` and
`D.Str` is the empty string with the uninitialized-value warning.

The no-match already handed the call to the built-in, but the built-in's
dispatch tried the class's own candidates again. It now skips them for that
receiver, and `Mu.perl` turns into `self.raku` as it does without a user
`perl`. This fixes `Str`, `Numeric`, `Int` and `perl`; `Bool`, `gist` and
`raku` already worked.

Hash::MultiValue now passes, and Duo and JsonC get past their first failure
(#21583).
