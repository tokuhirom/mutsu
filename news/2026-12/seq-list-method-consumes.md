# More methods consume the `Seq` they iterate

`any`, `all`, `one`, `none`, `tree`, `toggle`, `rotate`, `are`, `slice`,
`minpairs`, `maxpairs`, `pairup`, `collate`, `chrs`, `invert`, `Supply`,
`Capture`, `Hash`, `hash`, `flatmap`, `deepmap`, `duckmap` and `nodemap` left
a `Seq` readable (#23064). As in Rakudo, they now take its iterator, and a
second read dies with `X::Seq::Consumed`. `.tree(&closure, ...)` also works on
a `Seq` and a `Range`, and `.tree([&a, &b])` applies every closure.
