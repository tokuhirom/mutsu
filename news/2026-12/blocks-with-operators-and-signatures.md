# Blocks with `%%`, `x`, `//`, `?? !!` or a typed parameter are faster

Calls of blocks that use `%%`, `gcd`, `lcm`, `eqv`, `x`, `xx`, `before`, `after`, `..^`,
`(elem)`, a junction, `//` or `?? !!` with a captured variable no longer build a full
call frame. In `.map` and `.grep` this now also holds for a parameter with a type, a
`where` clause, `is copy` or a sub-signature. `$_++ for @a.map(-> $x { $x ?? $c !! $d })`
no longer dies: a branch that ends in a variable answers the variable itself.
