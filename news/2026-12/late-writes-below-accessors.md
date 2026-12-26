# A write in a later operand shows below an accessor, in hash composers and in smartmatches

Rakudo hands operands over as containers, so a write that a later operand of the
same expression makes is visible in an earlier one. mutsu now does this for the
last forms it missed (#23342):

- an accessor assignment that is written again: `f(($c.v = 3), ($c.v = 7))` passes `7, 7`;
- an element or `.item` below an accessor: `$c.v[0] + ($c.v[0] = 8)` is 16. The accessor still runs once;
- the values of a hash composer: `{a => $x, b => ($x = 2)}` is `{a => 2, b => 2}`;
- the left side of `~~`: `$x ~~ ($x = 2)` is `True`.
