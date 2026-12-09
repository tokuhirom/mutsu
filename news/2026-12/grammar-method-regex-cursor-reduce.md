# A grammar method can match by hand and reduce itself

A grammar `method` can now call a regex on its own cursor (`/.../(self)`),
not only on a `Match`, and reduce the result with the NQP cursor protocol's
`$cur."!reduce"("name")`, which runs the live parse's action of that name on
the cursor and hands the cursor back.

The subrule node a `method` leaves no longer fires an action named after the
method on its own: as in rakudo, only what the method reduced runs. Before,
the engine called the action a second time on a node without the regex's
captures, and that second `make` overwrote the first.

This is how Alma's operator rules (`method infix`, `method postfix`) parse:
with it, `say(1 + 2)` runs through Alma's parser and evaluator.
