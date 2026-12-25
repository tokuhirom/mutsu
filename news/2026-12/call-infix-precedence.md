# `[&f]` is an additive operator

`2 * 3 [&f] 4 * 5` calls `f(6, 20)`, `1 [&f] 2 [&f] 3` groups to the left and
`1 R[&f] 2 R[&f] 3` to the right. `[&f]` had the precedence of a list operator.
