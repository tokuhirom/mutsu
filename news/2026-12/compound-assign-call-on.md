# Compound assignment through a call on an expression

`$c() ~= "a"`, `(&e)() += 1`, `&e() //= $x` and
`(sub () is raw { $s })() ~= "q"` died with "Cannot modify an immutable
value", while the plain `=` form and the named call `e() ~= "a"` already
wrote through the container an `is raw` routine returns. A compound
assignment whose target is a call on an expression now expands like the
named-call form: the call is read for the current value, and the combined
value is written through the returned container (#20494).

The callee is evaluated once. A plain variable is read twice, a declaration
called on the spot is called by its name afterwards, and any other
expression is held in a temporary.
