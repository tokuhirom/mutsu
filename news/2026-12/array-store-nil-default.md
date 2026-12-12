# `Array.STORE` decays a stored `Nil` to the array's default

`@a.STORE((Nil, 3))` stored a raw `Nil` element, so `@a[0].raku` said `Nil` where rakudo says
`Any`, and an `is default(7)` array kept `Nil` instead of `7`. `Array.STORE` is list assignment
into the array, and an Array element is a `Scalar`, which cannot hold `Nil` (ADR-0049). The
`STORE` row now decays each `Nil` element to the array's own default (`is default`, the element
type object, or `Any`) before storing; a `List` initialised through `STORE` keeps its `Nil`
(#21121).
