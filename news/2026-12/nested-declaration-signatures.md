# `my ($a, [$b, *@c]) = …` destructures the nested signature

A declaration with `=` now takes a nested signature apart in every shape that
rakudo accepts: `[$b, $c]`, `($b, *@c)`, groups inside groups, and a variable
that is destructured as well (`$b [$c, $d]`). Types, `where` and literals inside
a group are checked. Before, all but the plain `($b, $c)` group were read as if
their variables stood in the outer list.

A group takes one value of the list, whatever it is: `my ($a, ($b, $c), $d) =
1, 2, 3` leaves `$c` undefined where it died with "Index out of range".

In an assignment to variables that exist already, an array composer
(`($a, [$b, $c]) = LIST`) is a new array that takes the rest of the list, and
`(my $a, (my $b, my $c)) = LIST` assigns to the inner declarations. Both died
with "Cannot modify an immutable …".
