# A built-in value's late-row method walk reuses its owner list

A method that `MRO_EARLY` routes through the receiver's MRO and roles (`Any.head`/`tail`
with an argument, `Cool.encode`, `fmt`, ...) rebuilt that owner list on every call. On a
plain built-in value such as an `Array` or a `Str`, the list depends only on the
type, so it is now computed once per type and reused. `@x.tail(*-1)` costs 14% fewer
instructions (78.7k -> 67.4k Ir per call), and a FunctionalParsers-style
`sequence`/`symbol` combinator loop costs 4.4% fewer (#22212).
