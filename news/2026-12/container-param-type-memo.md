# Memoized parameter type checks of plain built-in containers

An untyped `@` parameter checks `Positional` and `PositionalBindFailover` of
every Array it binds, and inside a module each check took the full,
uncached type walk: about 9k instructions apiece. A plain `List`, `Array` or
`Hash` has its class and roles fixed by its built-in kind, so its nominal
type checks are now remembered per (container kind, type) in the same memo
that already answers user-class instances, for as long as the registry is
unchanged and the name still means its own type in scope.

A call to NativeHelpers::Array's `copy-to-carray(@items, $type)` drops about
12.5k instructions, and the Find-clusters benchmark's seeded 300-point,
10-step run goes from about 11.3 s to 10.8 s (issue #21074).
