# `@a but R` copies the array

`@a but R` wrapped `@a`'s own node in a `Mixin`, so the result shared the
original's elements: a `push` on the copy also grew `@a`, and a store into
`%h but R` landed in `%h`. In rakudo `but` is `.clone.does(R)`, a new object.

ADR-20967 slice 3 makes `but` on an Array, List or Hash clone the node first
(the copy starts with the original's composition, so `$b but S` is
`Array+{R}+{S}`) and compose the role onto the copy's node in place, the way
`does` now composes onto the shared node. The original keeps its elements
and its type, and every holder of the copy sees the role.
