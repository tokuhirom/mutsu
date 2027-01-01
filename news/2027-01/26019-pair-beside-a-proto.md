# A pair argument in the error of a failed multi dispatch

`b($pair)` passes the pair as a positional argument. When no candidate takes
it, a family with a `proto` now fails with `X::Multi::NoMatch` and
`b(Pair:D)`, as Rakudo does, instead of "Too few positionals passed". The
profile of a multi method lists such a pair as `Pair:D` too, and named
arguments after the positional ones (#26019).
