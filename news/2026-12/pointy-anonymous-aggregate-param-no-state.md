# A pointy block's anonymous `%` / `@` parameter declares no phantom `state`

A pointy block whose parameter is an anonymous hash or array
(`-> % ( :@rgb ) { }`, `-> @, $y { }`) also declared an anonymous `state`
hash or array at the top of the enclosing block (#22022). The parameter was
read by the bare-`%` / bare-`@` term parser, which records such a declaration,
and only the anonymous `$` parameter forgot it. Rakudo declares none.

The block behaved correctly, but the enclosing sub looked like a `state` sub:
its state cells were set up on every call, and a module containing one took the
extra shared-body capture compile at load, which is how CSS::Writer reached
#21821. An anonymous `%` / `@` parameter now forgets the name it minted, as an
anonymous `$` parameter does. A bare `%` or `@` term is still an anonymous
`state` variable.
