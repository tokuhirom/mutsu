# Enums declared in code are in their package from the start

An `our` enum, plain constant or package written in a block, a branch or a sub
that has not run is in its package all the same: after
`sub never { enum E <A B> }`, `E::A`, `E.enums` and `A` work, as in Rakudo
(#23642). A value from an expression is computed once. A key of such an enum
does not replace a type of the same name.

An endless sequence whose next term cannot be deduced (`2, 3, 5, 7, 11 ... *`)
now hands out its seeds and fails only when the next term is asked for.
