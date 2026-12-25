# A compiled body enters a sub's compiled body directly

A specialized routine that calls a small helper sub now runs the helper on the
arguments where they already are, instead of making an ordinary light call.
`$s.substr($i, 1)` on a plain string takes a shorter way too.

A loop that hands each character of a string to an `is-letter` helper takes
507 ns a character instead of 678 (rakudo: 313).
