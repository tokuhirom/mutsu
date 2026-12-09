# A `BEGIN` that calls its own code variable runs at parse time

A `BEGIN` whose body declared a code variable and called it by name
(`BEGIN { my &f = -> \p { p * 2 }; $x = f(21) }`) was refused by the parse-time
loader ("it calls f, which is neither core nor reachable") and kept in the
BEGIN-time prologue, holding back every later `BEGIN` of the unit.

A callee the body declares as `my &f` is now its own, unless the unit has a
routine `f` too (a body that declares `my &f` in an inner block and calls `f`
outside it then calls the unit's, which the analysis already handles). Such a
`BEGIN` runs when the parse reaches it, as on rakudo (ADR-20414, #20166).
