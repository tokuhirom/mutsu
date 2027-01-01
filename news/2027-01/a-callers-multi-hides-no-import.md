# `::("&o")` does not see the `multi o` of a caller

`use M; sub f { ::("&o")(1) }` called from a closure, a `.map` block or a routine that declares a
`multi o` of its own answered that one instead of the routine that `M` exports (since #26109). The
compiler now records which imports the routines around a symbolic name hide, and the lookup asks
that record. A `multi` that is around the symbolic name still hides the import.
