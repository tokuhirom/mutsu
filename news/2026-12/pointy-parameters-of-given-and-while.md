# `where`, `is raw` and `$_` as the parameter of `given`, `with`, `if` and `while`

- `given 3 -> $x where 4 { ... }` checks the `where` clause. It was ignored, in
  `with` and `if` too.
- `given $a -> $x is raw { $x++ }` writes `$a`; the parameter was read-only.
- After `given 3 -> $_ is copy { ... }`, `given $a <-> $_ { ... }` or
  `while COND -> $_ { ... }` the enclosing `$_` has its value again. It read `Nil`.
- `while COND -> Int $x { ... }` checks the type and a `where` clause, `is raw`
  writes the condition's container, and closures over `$x is copy` keep the
  value of their own pass.
