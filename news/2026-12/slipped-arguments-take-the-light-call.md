# Calls that pass arguments on with `|` are faster

A named routine called with a slip, `f(|@a)` or `f(|c)`, now spreads the slip
first and then runs as the call `f(1, 2)` would, on the same fast path. Until
now every such call went through the general dispatch, at about ten times the
cost of a plain call. A block that only hands its arguments on,
`-> |c { f(|c) }`, runs on the light closure call too.
