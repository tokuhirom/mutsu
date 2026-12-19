# `my $y := $i` on a native `int` no longer takes the general store

Binding a name to a native-typed local (`my int $i; my $y := $i`) declined
the fused alias-bind lane, because that lane only accepted untyped sources.
The bind then ran the general store, which mirrors both names into the
environment on every execution, and every later `$i = $i + 1` on the
now-shared cell ran the general store as well. The lane now accepts a
native `int`/`num`/`str` source and puts the source's type on the shared
cell, as the general store does. A step of a proven `my int` counter that
holds such a cell (`$i = $i + 1`, `$i++`) writes through the cell, and a
plain store into it takes the cell store lane, whose own check of the
cell's `int` constraint answers it.

In a `while` loop, `my $y := $i; $x = $y` went from about 21.4k to 3.7k
instructions per iteration, and `$x := $i` from about 17.9k to 13.7k (#22399).
