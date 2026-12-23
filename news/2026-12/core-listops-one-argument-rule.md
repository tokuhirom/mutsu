# `sum`, `slip`, `list`, `map`, `head` and `tail` follow the one-argument rule

`sum(@n, 1)` counted the elements of `@n` as addends, `list(@n, 4)` took `@n`
apart, and `head(2, n)` with a sigilless `n` returned the list itself. A lone
list argument is now the list, and several arguments are one element each, as
in rakudo (#23245).
