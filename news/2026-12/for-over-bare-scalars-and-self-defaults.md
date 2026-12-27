# `for $p` writes the elements of a bound array; `self` in defaults

- `my $p := @a; for $p <-> $x { $x++ }` replaced the whole of `@a` with the
  last element. It now changes the elements, and so does `for $p` over a
  `Positional $p` or `$p is raw` parameter.
- `self` works in the defaults and `where` clauses of a method literal and of a
  `my method`: `my $m = method ($x = self) { $x }; 3.$m`.
