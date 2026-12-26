# Assigning to a call that answers a List

- `sub l { ($x, $y) }; l() = 3, 4` stores in `$x` and `$y`, as `($x, $y) = 3, 4`
  does; it died with "Cannot modify an immutable List". An element that is no
  container is named by the error (#23611).
- A `uint` variable or element no longer ranks as an `int` argument of a `multi`,
  and an operation on an `int` beside `uint` and `int` candidates is not
  ambiguous (#23866).
- The replacement of `s///` reads what code of the pattern assigned:
  `s/ {$x = "z"} a /$x/` (#24508).
