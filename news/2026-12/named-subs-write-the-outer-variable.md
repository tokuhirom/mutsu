# A named sub writes the variable around it, wherever its block runs

A `sub` declared in a block that runs later or elsewhere (`gather`, `start`, a
block stored in a hash or passed to a routine) assigned a copy of an outer
scalar: `my $i = 0; my @r = gather { sub f { $i++ }; f(); f(); take $i }` gave
`[1]` and left `$i` at 0. The block and its subs now share the variable with
the scope outside (#23982).

A nested sub that assigns a variable which the routine has rebound with `:=`
now assigns the container the variable is bound to, not the old one (#23904).
