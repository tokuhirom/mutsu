# Compile errors say what rakudo says, and point where rakudo points

Four groups of compile errors differed from rakudo's (#24817).

An error that rakudo finds after it has parsed the unit is now reported together with the unit's worries, as "Other
potential difficulties", in one `X::Comp::Group`. An error of the parse itself comes with the worries the grammar has met
by then, and with no others.

A regex that does not end was always "Regex not terminated." at the end of the source. The parser now walks the regex the
way rakudo's grammar does: `/a; b` complains about the `;`, `/<"a"/` about the `<` and the `"`, `/(a]` about the missing
`)`, `/<a(1)/` about the missing `>`, and `{ say /abc }` stops at the `}`. Each part of such an error has its own place,
as have the two complaints about `5.`.

Code that rakudo refuses is refused with its message: `say x 3` with no routine `x`, `Int 3`, `do-1`, `...1`, `(if)`,
`&& 1`, `* 3 4`. An error in the closure of a `qq[...]`, `q:c/.../` or `qqw[...]` has a place now, as it had in `"..."`.

`* = 5` died of an internal error; it is `Cannot modify an immutable Whatever (*)`. An assignment to a value is also
accepted by the parser where a list item stands (`map(* = 5, @a)`, `[1 = 5]`), and dies when it runs.
