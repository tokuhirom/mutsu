# Statements in parentheses answer their container

- `(do $x)`, `(try $x)`, `($x if $c)`, `($x with $c)`, `(do given $c { $x })` and
  `(quietly $x)` answer the variable itself, so what receives them can write it:
  an `is rw` or raw parameter, `my \z = ...`, `given`, `with`, `for`, a list item,
  `+=` and `.=`. Most of these died with "Cannot assign to an immutable value",
  and `(do $x) .= succ` and `with (do $x) { $_ = 9 }` silently wrote nothing.
- `($c ?? $x !! $y) .= succ` stores through the chosen variable.
- `list($x, $y)` is the List `($x, $y)`, whose items are the variables:
  `$_++ for list($x, $y)` writes both.
