# Typed required named parameters bind on the light path

A sub with a typed required named parameter (`Int:D :$d!`, `UInt:D :degree(:$d)!`)
took the general binder on every call, because the light named-call plan only
served typed named parameters that were optional. A required one is never bound
when omitted, so the light plan's own missing-argument error and its full type
check (smiley and subset included) cover it. `sub f(Int:D :$d!)` called as
`f(:d(3))` went from about 2.5 µs to the light path's cost; this is the shape of
Math::Splines' `b-spline-basis-value` in Anton's Quantile-regression bench.
