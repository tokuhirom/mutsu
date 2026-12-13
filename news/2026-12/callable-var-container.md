# `my &f` is a `Scalar` container whose `.of` is `Callable`

`&f.VAR` on a `my &f` variable answered a descriptor named `Sub` with `.of`
`Mu`, so `&f.VAR.of.of` died (Trait::Traced reads it for every `&` variable).
It is now a `Scalar` whose `.of` and `.default` are `Callable` (or the
`Callable[T]` of `my T &f`), as in rakudo. A `&` name with no container, a
routine declaration (`sub h {}`) or a readonly `&` parameter, answers the
routine itself, so `&h.VAR.name` is `h` (#21610).
