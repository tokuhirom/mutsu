# `map { ... }, LIST` writes the items of `LIST`

`map { $_++ }, @a[1..2]` writes `@a`, and so do `grep`, `first` and
`.flatmap` over a slice. `map { .value++ }, %h` writes the values of `%h`, and
the Pairs that `my @p = %h` stores share its containers.

A `.map` block may put an `is copy` parameter beside an `is rw` one. An item
without a container is refused by `is rw` and cannot be assigned through
`is raw`, also when the block takes several items or the array variable is bound
to a `List`. `-> (:$value is rw)` is refused at compile time.
