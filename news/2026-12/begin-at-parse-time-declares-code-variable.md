# A parse-time BEGIN may declare a code variable

`BEGIN my &twice = sub ($x) { $x * 2 }` waited for the BEGIN-time prologue.
Every `BEGIN` after it waited too (#20321). It now runs at parse time, and its
replay declares `&twice` with the routine it made, as `BEGIN my $x = EXPR`
already did for a scalar.

A later `BEGIN` that calls `&twice` still waits for the prologue. The unit's
code variables are not yet among what a parse-time `BEGIN` may reach.
