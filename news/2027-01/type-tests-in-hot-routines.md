# Faster type tests in hot routines

- `@v ~~ Positional:D`, `$x ~~ (Array:D | List:D)`, `$x ~~ C[T]` and
  `@v.all ~~ Numeric`, as argument checks use them, now run inside the compiled
  form of a routine, as does `return True`. A method that checks its arguments
  this way is about five times as fast in a debug build.
