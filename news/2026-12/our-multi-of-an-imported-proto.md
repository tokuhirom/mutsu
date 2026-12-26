# `our multi` extends an imported `proto`, and other small differences

- `our multi` is taken where its scope imports a `proto` of that name.
- The traits of the setting (`is revision-gated`, `is inlinable`) are taken on
  a sub inside `EVAL`.
- `class C::<a> { }` is refused, and so is `.^nominalize` of a type that is no
  subset, coercion or definite type.
- `$(Nil)` in a regex matches nothing.
- `&f` of a `multi` without a `proto` gets every element as the step of a
  sequence.
