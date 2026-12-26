# `eqv` runs the Seqs inside its operands (#24367)

`((1, 2).map(* + 1), 5) eqv ((2, 3).Seq, 5)` was `False`, and two lists holding
different `.map`s that had not run were `eqv`: the walk compared such a `Seq`
without running it. It now runs both, at any depth, as Rakudo does, so
`is-deeply` on nested data with `.map` or `gather` in it compares the values.
The Seqs are used up by it, except in an object's attributes.

Two finite lists marked `lazy` (`(1, 2).lazy eqv (1, 2).lazy`) now throw
`X::Cannot::Lazy` as infinite ones do, and a lazy one is not `eqv` one that is
not lazy.
