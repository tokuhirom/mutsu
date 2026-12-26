# Adverbs, `sprintf` flags and Unicode properties

`grep` and `first` refuse adverbs that exclude each other, such as `:k` with
`:v`, and say which ones. An `:as`, `:with` or `:by` that cannot be called is
ignored, as Rakudo does, and `rotate` ignores named arguments. A count of `Inf`
or `NaN` that is no `Int` is an error in `rotate`, `skip`, `combinations`,
`substr`, `head`, `tail`, `pick` and `roll`. `match` with `:nth(0)` is an error
also when nothing matches.

`sprintf('%05s', -1)` puts the zeros before the sign, `%+f` shows the sign of
`NaN`, and `%u` and `%c` refuse a precision.

`uniprop` reads `Line_Break` and `East_Asian_Width` from tables made from the
Unicode data. `wordcase` starts a word at a letter only, `samemark` keeps a mark
that begins the text, and `.raku` no longer escapes the Thai and Lao vowels AM.
