# The clones of a closure share the `state` of its `ENTER` block

- `sub mk { { ENTER { state $n = 0; say ++$n } } }`: the closures of two calls
  of `mk` count on together, as in rakudo. Each started from its own 0. The same
  holds for `once` and `$` there, and for a routine declared in a loop.
