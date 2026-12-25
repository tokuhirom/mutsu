### Small differences of the built-in types

- `"x".fmt("%d")` is refused as `sprintf("%d", "x")` is. It answered `0` (#23962).
- The implicit invocant of an `our method` or a `my method` takes only an object of
  the class, and the signature names it.
- `.rand` of a range of `Instant`s or `Duration`s is one of them, a `Blob` is no
  left operand of `x`, and `$buf.elems = 3` says `Cannot modify an immutable Int (2)`.
- The argument of `is default(...)` runs once on a variable without an
  initializer (#23939).
