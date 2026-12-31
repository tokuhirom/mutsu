# A type check can read the variable that is being updated

`$x++` and `$x += 1` hung when the `where` of the variable's type, or the
operator, read `$x` itself. They run outside the variable's lock now, and the
update starts over when another thread changed the value in between.

`cas` with a block on a `Proxy` dies with "A Proxy container does not know how
to do an atomic load", as in Rakudo. It never ended. `cas` on a missing element
of a typed array checks the type.
