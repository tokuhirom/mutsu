# Routines with `state`, `once`, `FIRST` or `samewith` take the light call

A sub that declares a `state` variable, has a `once` block or a `FIRST`
phaser, or calls `samewith` used to lose the light call frames and run in the
general one. The light frames now do what those need themselves: load and
store the `state` variables, name the clone a `once` is keyed by, and say
which routine `samewith` calls again. A sub that uses one of them pays for
that and nothing else, and a call that never reaches its `samewith` hardly
pays at all.

A `state` sub called from inside `sub MAIN` was resolved anew on every call;
it is not any more.

Two answers change. A call that returned before its `state $n` ran stored a
caller's variable `$n` as the first value; and a sub called as `P::tick(...)`
from outside its package and as `tick(...)` inside had two separate `state`
variables.
