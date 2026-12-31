# Operators declared `is assoc<list>` under `R`, `Z` and `X`

A chain such as `1 Rop 2 Rop 3` or `@a Zop @b Zop @c` of an operator declared
`is assoc<list>` is one call with all the operands, and so are the rows of
`zip(:with(&infix:<op>))`; they were called in pairs. Chaining `op` with `Rop`
is refused at compile time. `reverse($blob)` reverses the bytes of a `Blob`
(#25612).
