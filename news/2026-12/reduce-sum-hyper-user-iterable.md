# Reductions, `sum` and hyper operators iterate a user `Iterable`

A class that does `Iterable` with its own `iterator` (Dan's `Series`) is the
list it iterates under the single-argument rule, but `[+] s`, `sum s` and
`s >>+>> 2` read it as one number. Reductions now fold over a non-itemized
`Iterable` instance operand (a `$`-variable stays one item, as in rakudo), the
`sum` routine folds over a lone `Iterable` instance and reads every other
instance through its `Numeric`, and the hyper operators distribute per
rakudo's `HYPER` candidates: over a `Positional` instance against anything,
and over an `Iterable`-only instance only against another list (#21443).
