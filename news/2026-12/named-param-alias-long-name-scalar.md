# A named alias called by its long name binds a Scalar's value

`sub n(:v(:@vector)) { ... }` called as `n(vector => $s)`, with `$s` a
Scalar holding a Seq, bound `@vector` to a single itemized element
(`($((1, 2, 3).Seq),)`), while `n(v => $s)` bound `(1, 2, 3)` (#21695).
The match on the primary name already bound the Scalar's value; the match on
an alias key passed the Scalar itself.

The alias-key match now decontainerizes the argument as the primary match
does (only an `is rw` / `is raw` parameter keeps the caller's Scalar).
Math::DistanceFunctions' `norm(vector => ...)` gets the vector's elements
again, and its `t/02-distance-functions.rakutest` passes 14/14.
