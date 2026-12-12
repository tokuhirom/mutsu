# An `is raw` multi called through its code object reads its arguments

An `is raw` (or `is rw`) multi called as `&f(...)`, through a `my &g` alias
or as a routine imported from a module ran its whole body under the
"keep every scalar's container" mode meant only for the tail of an rw
routine. So `x.elems` on a sigilless parameter saw a Scalar wrapping the
argument and answered 1, and Slippy::Semilist's exported
`postcircumfix:<{|| }>(\SELF, \indices) is raw` could not index the hash it
was given. A compiled routine now enters its body with that mode off, since
its own compiled return already captures the container. Slippy::Semilist's
test suite now passes. (#21250)
