# `~$obj` on a built-in instance takes the native `Str` row

Prefix `~` and interpolation of a `Duration`, `Date`, `DateTime`, `Version`
or other built-in instance called `Stringy` through the general method
dispatch, which called `Str` through it a second time: about 74k
instructions per `~$d`, against 6.8k for `$d.Str`. With no user `Str` or
`Stringy` in the class's MRO, `~` now calls the native `Str` row directly,
resolved once per receiver shape and registry generation as a `.Str` call
site does. On a release build, `$s = ~$d for ^20000` drops from 1,479M to
164M instructions (`.Str`: 140M) and from 943k to 103k allocations
(`.Str`: 83k). 200,000 iterations take 0.12 s instead of 1.20 s; raku
2026.11 takes 0.61 s (#19520).
