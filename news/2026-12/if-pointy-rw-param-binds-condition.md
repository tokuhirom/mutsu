# A pointy `if`'s `is rw` parameter writes the condition's variable

`if $x -> $t is rw { $t = 5 }` left `$x` at its old value, while the same
block under `with` wrote it (#20932). A pointy `if` whose signature needs the
real binder (any trait, type, default or several parameters) evaluates its
condition into a hidden scalar and calls the block with that scalar as its one
argument. The scalar was *assigned* the condition, so the `is rw` parameter
bound a fresh container.

The hidden scalar is now *bound* (`:=`) to the condition. A variable or an
array or hash element condition hands its own container to the binder, so the
write reaches it, as in rakudo. A literal condition stays a bare value, and an
`is rw` parameter refuses it with `X::Parameter::RW`, also as in rakudo.
`is copy`, typed and readonly parameters are unchanged.
