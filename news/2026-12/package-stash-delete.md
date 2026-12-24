# `:delete` takes a symbol out of a package's stash

`Pkg::<$x>:delete` answered `Nil` and removed nothing. It now answers the value
and removes the symbol, for variables, routines and types, through `Pkg::<…>`,
`Pkg.WHO<…>`, `GLOBAL::`, `PROCESS::`, a slice, an adverb and `.DELETE-KEY`.
The code of the package keeps the variable it declared, and a later store to
`$Pkg::x` makes a new symbol. A lexical scope (`MY::<$x>:delete`) refuses
(#23575).
