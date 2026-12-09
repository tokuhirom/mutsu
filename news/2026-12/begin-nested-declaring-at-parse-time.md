# A nested `BEGIN my $x = EXPR` runs at parse time

A blockless `BEGIN my $x = EXPR` inside a block or a routine used to be refused
by the parse-time loader as "an escaping declaration" and kept in the BEGIN-time
prologue, where it ran after every `use` of the unit and held every later
`BEGIN` back with it (ADR-17558 §7.1). It now runs when the parse reaches it,
as on rakudo, and declares `$x` in its own block: the variable starts plain, the
block's later `BEGIN`s read what it was left with, and the replay declares it
with that value, which each entry of the block or routine starts from.

The initializer now sees the unit as the parse has made it so far:
`my $u = 1; { BEGIN my $p = $u; say $p.raku }` prints `Any`, as rakudo does,
where mutsu printed `1`.

A nested `BEGIN` that reads `$*R` or `$*CU` waits for the prologue: at parse
time those name the compunit, not the block's scope. A code variable
(`BEGIN my &f = ...`) and a destructuring declaration in a nested scope also
still wait (ADR-20414, #20166).
