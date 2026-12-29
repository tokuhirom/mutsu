# `Nil` through an alias of a typed container, `min`/`max` of a junction, `MY::<$x>` in a class body

- `for @a { 1 && ($_ = Nil) }` over a `my Int @a` (and the same through an
  `is rw` parameter, a hash value or a typed scalar) resets the element to
  `Int`; it was refused as a type error.
- `min`, `max` and `minmax` with a junction among the values compare as Rakudo
  does: a junction is neither less nor more than another value, and a `minmax`
  range with a junction at an end threads over it.
- `MY::<$x>` in the body of a class, role or grammar reads and writes that
  body's `my $x`; it answered `Nil` (#25457).
