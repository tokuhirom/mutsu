# A phaser in expression position takes the whole comma list

`INIT`, `BEGIN`, `CHECK`, `ENTER`, `LEAVE` and `END` used as an expression
now take the rest of the comma list as their operand, as `once` already did
and as Rakudo does. So `10 - INIT 2, 3` is `10 - (INIT 2, 3)`, and
`my $x = BEGIN 1, 2` holds the list. Before, the phaser stopped at the first
item (#22214).
