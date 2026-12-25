# An operand shows a later operand's write

`f($c.v, ($c.v = 7))` hands `f` the value 7 twice, as in Rakudo, where an
operand is passed as its container. That now holds for `is rw` accessors,
`$x || 3`, `$x // 3`, `1 && $x`, `do { $x }`, `(my $y := $x)` and sigilless
names, in calls, operators and lists (#23342).

A `my $y := $x` no longer outlives its block: a later block that declares `$x`
and `$y` anew wrote one through the other.
