# EVAL's CHECK-time checks see a non-literal `use lib` and `need` + `import`

Rakudo evaluates a `use lib` argument at BEGIN time, so the CHECK-time checks
already know the modules found through that path. In an `EVAL`, mutsu
evaluated a non-literal argument (`use lib $dir`) only when the unit ran
(#13441). The checks could not find a module that only that path holds, so
`EVAL q[use lib $dir; use M; T.new]` died with `Undeclared name: T`.

Now a top-level `use lib` whose argument reads only the calling scope is
evaluated ahead of the checks, once. One that reads a variable or constant the
unit declares keeps its place.

A `need` before any `use lib` or `BEGIN` now also loads ahead of the checks.
They then read its module's qualified names from the registry instead of its
source. An `import` after a `need` counts as a `use` with the same tags, so
`EVAL q[use lib $dir; need M; import M; T]` no longer reports `T` as
undeclared.
