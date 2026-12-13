# `my $x := $y` between two plain scalars takes a short store

A `:=` declaration of a `$` scalar whose source is another `$` scalar of the
same frame ran the general store, about 10,600 instructions of name-keyed
bookkeeping (env mirrors of both names, the ancestor-frame splice, the alias
key) to seat one shared container in two slots. When neither variable is
reached by name (no closure, named sub, reflective lookup or thread sees
either one), the store now seats the container directly: the source's own
cell, or a fresh cell around its value, decided writable and named after the
source so `.VAR.name` still reports it. `for ^100000 { my $t := $y }` drops
from ~14.7k to ~5.1k instructions per iteration (172 ms to 52 ms on a
profiling build). Part of #17874.
