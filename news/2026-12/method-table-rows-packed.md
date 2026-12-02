# The method table's rows no longer cost the loader 11,000 relocations

The built-in method table answers about 3,800 method rows. Each row was a
`MethodRow` whose owner and name are `&'static str`s, and the table kept an
array of pointers to all of them. In a position-independent executable each
of those pointers is a relocation, which the dynamic loader writes, and so
faults in, at every start whether or not a method is ever called (#19798).

The table now keeps each row by value as a `PackedRow`. Its owner and name
are indices into the sorted name tables the compile-time index already
builds, so only the handler's function pointer, and a non-empty list of
named arguments, still need the loader. The families keep writing their rows
as `MethodRow`s. Those are read only by compile-time evaluation, so they
leave the binary.

The loader's relocations in `.data.rel.ro` drop from 64,188 to 53,212, and
the section shrinks by 110 KB. `benchmarks/bench-startup.raku` runs 2.8%
fewer instructions. Method-call benchmarks are unchanged, within ±0.7%.
