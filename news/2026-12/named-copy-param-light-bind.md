# Named `is copy` parameters bind on the light path

A sub with a named `$` scalar `is copy` parameter (`:$knots is copy = Whatever`)
took the general binder on every call. The light named-call plan now binds it:
the parameter is left writable and registers its type constraint, as the
positional light bind already does for a positional `is copy`. It holds the
argument's value, so a `$` copy of an `Array` is still that `Array`, as in
rakudo. This is the shape of Math::Splines' `b-spline-basis` and
`chebyshev` in Anton's Quantile-regression bench.
