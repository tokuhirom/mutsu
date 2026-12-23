# Named parameters beside a slurpy

- A named parameter after a positional slurpy is type checked as any other
  (#23313): `sub a(*@r, Int :$x) { $x }; a(1, x => 'a')` printed `a`.
- A call that lacks a required named argument is a run-time error when the
  signature has a positional slurpy or a `|c` (#23314). It was refused at
  compile time.
- A `Nil` passed into a `*%o` reads back as `Nil`, not `Any` (#23300).

A zip operand that is only a `*` repeats `Any` (#23302): `(*,) Z (1, 2)` is
`((Any, 1), (Any, 2))`.
