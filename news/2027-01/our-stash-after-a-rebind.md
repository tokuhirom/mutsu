# `$OUR::x` after `$x := $y`

- `our $x = 1; $x := $y` binds the lexical `$x` alone: `$OUR::x`, `OUR::<$x>`
  and `$GLOBAL::x` keep the container of the declaration, and stores through
  them no longer reach `$y` (#26062). In a named package `$P::x` still follows
  the binding.
- `OUR::<$x>` and `$GLOBAL::x` give the value, not `(Any)`, in a program with a
  class whose body has a `BEGIN` that reads `$x`.
- `class C { enum E (a => 1 + 1); do { has $.x = BEGIN { 4 } } }`: the
  attribute is 4, not `(Any)`.
