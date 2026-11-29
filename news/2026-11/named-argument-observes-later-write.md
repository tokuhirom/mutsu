# Named arguments observe later writes to their source

A named argument whose value is a scalar variable now carries that variable's shared container through the sub-call path. Writes made while evaluating a later argument are visible when the callee binds the named parameter.

A writable `given $scalar` topic shares the source scalar's container, so a Pair or named argument built from `$_` observes later topic writes in the same block. The `with` staging slot keeps its existing raw-value handling.
