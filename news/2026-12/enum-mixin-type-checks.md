# An enum value with a role mixed in keeps its type

An enum value with a role mixed in (`b but R`) failed to bind to a `Mu`
parameter ("expected Mu but got Int"), did not smartmatch its own enum type,
and `.isa(Int)` on an `Int`-based enum value was `False`. Enum values now
answer `Mu`, `Any` and their base type's MRO (`Int`/`Str`, `Cool`), and a
mixin is matched as the enum value it wraps, as in rakudo. This fixes PDF's
`t/indobj-name.t` (#22877).
