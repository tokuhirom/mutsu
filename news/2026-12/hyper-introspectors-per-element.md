# `».WHAT` and the other introspectors hyper per element

mutsu treated `».WHAT`, `».WHO`, `».HOW`, `».DEFINITE` and `».WHERE` as
target-level special forms, answering the invocant's own type:
`(1,2).Seq».WHAT` was `(Seq)`. rakudo 2026.11 hypers them like any other method
-- `((Int) (Int))` -- and they are not nodal, so a nested List is descended into
(`((1,2),(3,))».WHAT` is `[(Int, Int), (Int,)]`). The special case is gone, and
the two local tests that pinned the old behaviour now expect rakudo's output
(maintainer decision on #21487).
