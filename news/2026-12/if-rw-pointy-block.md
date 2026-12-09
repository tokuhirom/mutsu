# `<->` after an if condition opens a read-write pointy block

`if $cond <-> $c { ... }` was a parse error: the comparison parser read the
`<` of `<->` as less-than. `<->` is now never an infix `<`, and the
`if`/`elsif` binding parser accepts it, marking each parameter `is rw`
(#20639). The write-through of such a binding to the condition's container is
tracked separately in #20643.
