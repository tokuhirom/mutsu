# `5.isa(Int|Str)` answers `False` instead of failing dispatch

`Mu.isa` and `Mu.does` take their type argument as `Mu`, so a Junction binds as
a value whose type is `Junction`: rakudo answers `False` for
`5.isa(Int|Str)`. mutsu refused the call with `Cannot resolve caller
isa(Int:D: Junction:D)` (#21338). The rows now carry `JUNCTION_ARGS`, and the
dispatch table's guard step admits a Junction for an `ANY_ARGS` row so
flagged, as the MRO walk already did, so a shaped receiver like an `Int`
reaches the row too.
