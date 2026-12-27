# `.map(&block, :label(L))` takes the loop control of its label

`next L`, `last L` and `redo L` in the block of a `.map` that was given
`:label(L)` are for the `.map`, as in Rakudo. They left the enclosing loop of
that name before.
