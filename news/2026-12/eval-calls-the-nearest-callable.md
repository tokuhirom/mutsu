# A call in an `EVAL` reaches the nearest `&f`

`multi f($x) {…}; sub g(&f) { EVAL q[f(3)] }` called the `multi` and not the
parameter (#24149). A call in an `EVAL`'d string now names the nearest routine
around the `EVAL`, a `&f` variable or parameter included. A block's `sub f` over an
outer `proto f` also gives its own signature for `&f`.
