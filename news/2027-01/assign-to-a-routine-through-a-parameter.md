# A routine given to a raw parameter can no longer be replaced

- `sub f(\x) { x = 6 }; f(&say)` replaced the routine `say` for the rest of the
  program. It now dies with `X::Assignment::RO`, and `f($x is rw)` refuses a
  declared routine.
- `f(&c)` for a variable `my &c` shares the variable's container: `$x = { 9 }`
  in an `is rw` parameter reaches `&c`, and a value that is not code is refused
  with `X::TypeCheck::Assignment`.
