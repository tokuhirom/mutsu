# Comparator blocks of `sort` run without a frame

`@a.sort({ %h{$^a} <=> %h{$^b} || $^a cmp $^b })` called its block through the
full call protocol whenever an earlier statement (`@a.map({ $_ => 1 })`,
`for @a.kv`) had left the elements of `@a` in containers. The block now gets
the values of the elements and runs light, as the blocks of `map` and `reduce`
do. A block with an `is rw` or `is raw` parameter still sees the containers.

`<=>` on two plain numbers (`Int`, `Num`, `Rat`) answers directly.
