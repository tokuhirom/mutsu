# Loop kernels inline methods that construct an object

ADR-22539 stage O1 lets a loop kernel inline two shapes it used to decline:

- a method whose body ends in a construction, such as
  `method shift($d) { Point.new(x => $.x + $d, y => $.y - $d) }`;
- a call on the object that such a method returns.

The kernel keeps the constructed object as a *virtual temporary*: one machine word per
attribute, which only the next inlined call or accessor read may consume. No object is
allocated and no method frame is entered. These calls may now take `Int` or `Num` arguments
from the stack (`$p.shift(1)`), not only object slots.

Raku++'s `objects` benchmark loop is
`my $p = Point.new(...); $acc += $p.shift(1).len2`. Before this change it entered no loop kernel
and cost ~12,800 instructions per iteration. It now costs ~84 instructions per iteration.
`objects-steady` (one million iterations) runs in about 0.02 s, where rakudo takes 1.7 s and
Raku++ 0.066 s on the benchmark runner.

A construction stays real when any of the following holds:

- the class runs construction code (`BUILD`, `TWEAK`, a custom `bless`);
- any class declares a `DESTROY`;
- the temporary escapes (it is stored, pushed or passed on).

Every resolution is made at the kernel's entry under the guards loop kernels already use.
