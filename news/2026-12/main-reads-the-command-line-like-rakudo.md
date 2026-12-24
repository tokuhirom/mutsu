# `MAIN` reads the command line by rakudo's rules

A repeated option collects its values (`-n=7 --n` is `$[7, True]`; the last one
used to win), `:name` and `-/name` are options too, an option value can name an
enum value (`--x=True`), and option names need not be ASCII. After the second
positional a `--` is an argument like any other.

An option takes the next word only when its type refuses `True`: `--n 5` is a
flag and a positional for `Int :$n`, but a value for `Str :$n` and `:@n`.

The parameters then bind as in any call. `Rat` and `Bool` positionals work, an
`Int` parameter gets the `IntStr`, an integer no longer fits a `Num`, and a
number is ambiguous between `MAIN(Int)` and `MAIN(Str)`.

`%*SUB-MAIN-OPTS<coerce-allomorphs-to>` applies to option values as well,
`:bundling` rejects `-ab=3` and `-/ab`, and `&*GENERATE-USAGE` is the real
default generator (#23531).
