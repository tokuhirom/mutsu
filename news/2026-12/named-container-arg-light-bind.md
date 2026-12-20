# Passing an array by name to a `$` named parameter stays on the light call path

A call such as `f(knots => @knots)` into `sub f(:$knots)` used to leave the
light call paths for the general binder, because the binder would promote the
caller's container to a shared cell and register a writeback. For an untyped
`Array`/`Hash` that work is unnecessary: the parameter is bound to the
caller's own container, so in-place changes already reach the caller. Such
calls (sub and method alike) now keep the light path; typed containers and
`is copy`/`is rw`/`is raw` parameters still take the general binder.

Measured on Math::QuantileRegression's B-spline helpers (Anton's Quantile
benchmark), where `b-spline-basis(..., knots => @unit-knots)` is called per
data point.
