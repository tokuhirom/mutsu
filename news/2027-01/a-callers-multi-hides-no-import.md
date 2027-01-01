# `::("&o")` does not see the `multi o` of a caller

`use M; sub f { ::("&o")(1) }` called from a closure, a `.map` block or a routine that declares a
`multi o` of its own answered that one instead of the routine that `M` exports (since #26109). The
compiler now records which imports the routines around a symbolic name hide, and the lookup asks
that record. A `multi` that is around the symbolic name still hides the import.

A `multi` in a block below the `use` of an imported family adds its candidates to that family for
`::("&o")` and for an `EVAL`, a `proto` beside the `multi` opens a family of its own there, and a
block that repeats the `use` of the program no longer makes the code behind it forget what hides
the import.
