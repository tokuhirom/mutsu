# Routines with a `state` variable or a `once` block take the light call

A sub that declares a `state` variable, or has a `once` block, used to lose
the light call frames and run in the general one. The light frames now load
and store its `state` variables themselves, and name the clone a `once` is
keyed by, so such a sub pays for those two things and nothing else.

Two answers change with it. A call that returned before its `state $n` ran
stored a caller's variable `$n` as the first value; and a sub called as
`P::tick(...)` from outside its package and as `tick(...)` inside had two
separate `state` variables.
