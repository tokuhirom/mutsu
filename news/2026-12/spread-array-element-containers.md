# `f(|@a)` passes the containers of the elements

A parameter that is `is rw`, `is raw` or sigilless now binds the array's own
elements when they are passed with `|@a`: `swap(|@pair)` works, where it used to
die with "expects a writable container". Assigning an `is copy` parameter no
longer writes the elements of a slice passed as `|@a[0, 1]`, and
`for slip(@a) { $_++ }` writes the array.
