# A `for` loop's pointy parameters accept a `where` constraint

`for %h.kv -> Str $key, Int $value where -127 .. 127 { ... }` did not parse.
The `for` header's own parameter parser stopped at `where`, so the header
fell through to "Missing block". It now reads a `where` post-constraint after
the parameter's traits, as every other signature does.

The loop binds its parameters itself (the VM for one parameter, the compiled
bind prefix for several), and neither evaluates a constraint. Each constrained
parameter is therefore checked after binding by passing its value to a
one-parameter pointy block that carries the constraint. The smartmatch rules
and the `X::TypeCheck::Binding::Parameter` error ("Constraint type check
failed in binding to parameter '$n'") are the signature binder's own.

Imlib2, from the REA-only sweep (#20342), now loads.
