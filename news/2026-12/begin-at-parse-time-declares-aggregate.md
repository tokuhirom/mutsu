# A bare BEGIN may declare an array or a hash at parse time

`BEGIN my $x = EXPR` has run at parse time since ADR-18342 D5: it declares
`$x` in the unit, holding what `EXPR` gave. The same with an array or a hash
(`BEGIN my @log = 1, 2;`, `BEGIN my %h = a => 1;`) waited for the BEGIN-time
prologue, and so did every compile-time effect after it (#20166).

Now an array or a hash declared that way runs at parse time too. A later
`BEGIN` that extends it (`BEGIN @log.push(3)`) runs against the same
variable, and so does the unit, as on rakudo.

A `sub` declared inside a `BEGIN` block still keeps the `BEGIN` in the
prologue. Run at parse time, it would stay visible to the unit after the
block, where rakudo scopes it to the block.
