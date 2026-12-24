# An `our proto` of a class in a block registers once per run

The body of a class nested in a block or routine runs again for each entry of
the code around it, and its own `our proto sub` was refused as a redeclaration
the second time (`for 1..2 { my class B { our proto sub b(|) { * } } }`). The
same declaration running again is accepted now; two declarations of one name
are still refused.

`.Supply` on a Supply answers the supply itself again, so
`$s.Supply === $s` is True.
