# Closures thread over junctions in named arguments

`my &f = sub (Int :$b) { ... }; f(b => any(1, 2))` calls the closure once for
each value. It died with a type error.

`|$supply` and `|$channel` pass what the supply or the channel delivers.

`require` of a module that exports `MAIN` no longer runs that `MAIN`, unless the
`require` lists it. `my module S { ... }` can be defined later, `@!a` in a method
outside a class dies as `$!a` does, and `IO::Path.new` records the `$*CWD` it was
made in.
