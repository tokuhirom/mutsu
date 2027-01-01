# Element stores through what a call answers

- `A.m(@a)[1] = 7`, with a type name as the invocant, no longer fails with
  "Too many positionals passed": an array argument was passed as its elements,
  and a named argument as a pair.
- `$o.m($x)[3][1] = 2` makes the element that is missing, as `$o.m[3][1] = 2` did.
- A routine that answers a slice of its parameter (`sub f(@x) { @x[0, 1] }`)
  hands out the elements: `f(@a)[0] = 9` and `$_++ for f(@a)` write `@a`.
- `my $r = Int; $r[^2] = 1, 2` puts an Array into `$r`, not a Hash with the key
  `0 1`, and so does a slice store into a class's type object.
- `@o[0].m(:k<x>) = 3` and `%o<a><b>.m(|%n) = 3` pass the named arguments as
  such to the method of an element; they arrived as pairs.
  `@a[0].first({ … }, :k) = 1` is refused, as `$a.first({ … }, :k) = 1` was.
