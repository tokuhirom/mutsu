# `(BEGIN my @l)` declares `@l` in the scope around it

A `BEGIN`, `CHECK` or `INIT` written without a block inside an expression now
declares its variable, constant or routine in the scope it stands in, as
Rakudo's does. So `{ (BEGIN my @l).push(1); say @l }` prints `[1]`. Before,
`@l` was undeclared after the phaser, and `my $y = BEGIN my $x = 5` left `$x`
empty. The value of such a phaser is one container that every entry of the
scope shares. A statement `INIT my @l;` or `CHECK my $x = 5;` in a routine now
gives each call a fresh variable (#23217).
