# `our $x` keeps what a stash write stored before it

A package variable has one stash entry. mutsu, though, kept the bare
top-level `our $x` and its qualified spellings in separate stores, so a value
written before the declaration was lost (#20416):

- `GLOBAL::<$x> = 1; our $x; say $x` printed `(Any)`, where rakudo prints `1`.
- So did `$GLOBAL::x = 1`, `$OUR::x = 1`, and a `BEGIN` doing the same.
- `P::<$w> = 1` was not even visible as `$P::w`.

A qualified write to a top-level `our` variable now lands on its bare store
key, as it already did for `@` and `%` variables (#11031). A stash write
through any named package now stores where `$Pkg::w`, the stash and a later
`our $w` all read it.
