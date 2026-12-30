# `where`, `is raw` and `$_` as the parameter of `given`, `with`, `if` and `while`

- `given 3 -> $x where 4 { ... }` checks the `where` clause. It was ignored, in
  `with` and `if` too.
- `given $a -> $x is raw { $x++ }` writes `$a`; the parameter was read-only.
- After `given 3 -> $_ is copy { ... }`, `given $a <-> $_ { ... }` or
  `while COND -> $_ { ... }` the enclosing `$_` has its value again. It read `Nil`.
