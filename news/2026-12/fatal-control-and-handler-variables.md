# `fail` under `use fatal`, rethrown warnings and handler variables (#23524)

- `fail` in a routine compiled under `use fatal` throws at once, so
  `f() // 3` no longer sees a `Failure`.
- A warning that a `CONTROL` block rethrows reaches the next handler outwards,
  and execution continues after the `warn` when that one resumes it.
- A `CATCH` or `CONTROL` block reads a typed variable its block had not reached
  yet as its type object, or as its `is default` value.
- A `where` block that assigns to `$_` dies, instead of changing the value it
  checks.
