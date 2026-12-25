# Closures with `is copy` parameters, destructured parameters, `given` or inner closures are cheaper to call

Calling a closure held in a variable costs less when it has an `is copy`
parameter (`-> $x is copy { $x++; $x }`) or takes a list apart
(`-> ($a, $b) { $a + $b }`), when its body is a `given` with `when` clauses,
and when it makes closures of its own (`-> $x { @a.grep({ $_ > $x }) }`,
`-> $x { my &g = -> $y { $x + $y }; g(1) }`).
