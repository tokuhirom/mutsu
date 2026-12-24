# The parameter of a `.map` block is read-only

`(1, 2).map(-> $x { $x = 3 })` now dies as it does in Rakudo; so do `.grep` and
`.first`, and passing the parameter to an `is rw` parameter. `is copy` and
`is rw` parameters are written as before.

A type object held by the topic or by a read-only parameter is a value under a
subscript: `(Int, Str).map({ .[0] })` gives `(Int, Str)`, not `(Any, Any)`.
