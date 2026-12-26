# A forwarded parameter keeps its `Scalar`; `$LEXICAL::x` is itself as an argument

- `sub f($a) { state $z; g($a) }` lost the read-only `Scalar` that `g` had
  returned for its plain parameter, as did methods, `return`, `if` and `do`
  tails. Only the shortest call path kept it. A list returned that way was
  iterated element by element instead of as one item.
- `inc($LEXICAL::x)` and `inc($MY::x)` did not reach the variable when the
  callee was a method, a pointy block, took a named argument, or needed the
  full call frame.
- `die f($e)`, `fail f($e)` and `warn f($e)` report the message of an exception
  that `f` returned from its parameter; they printed `X::AdHoc()`.
- The nightly precompilation check compares cached and fresh bytecode. Names of
  temporaries for call results came from a process-wide counter, and the subset
  of an attribute's `where` got a new declaration number on every load; both are
  the same in every process now (#24825).
