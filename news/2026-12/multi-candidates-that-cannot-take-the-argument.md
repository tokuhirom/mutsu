# Multi candidates that cannot take the argument are no longer considered

Some candidates passed the applicability check although rakudo rejects them, and
only their rank kept them from winning: a `uint` or `num` parameter for a
`my int` variable, a `Variable` parameter for a routine or an array, and an `@`
parameter for an `IterationBuffer` (which an only `sub f(@a)` now refuses too).
Candidates are also ordered by what their declared types are, not by how they
are spelled: a constant value (`multi f(Origin)`, `multi f(Inf)`) is its class
refined by an equality check, a constant naming `Str but Role` is narrower than
`Str` and `Role`, `blob8` is `Blob[uint8]`, and a role's type parameter is the
type it was given (#23098).
