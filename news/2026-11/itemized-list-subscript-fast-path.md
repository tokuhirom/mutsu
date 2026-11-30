# An itemized List subscript takes the fast path

`$l[$i]` on a `$` variable or parameter holding a List (`my $l = (1, 2, 3)`, or the
accumulator of a functional `reduce` over a state tuple) went through the general subscript
path. Its preamble makes some forty receiver and index probes, about 2.3k instructions a read,
because the plain read declined an itemized List. An itemized List indexes exactly like the
List itself, so the plain read now admits it. Misses and holes still go to the general path.

The raw element read that builds a List out of another List's elements
(`($A[4], $A[1], ...)`) now answers a plain `Int` index on a List before the receiver probes the
other shapes need.

Together they cut bench-ripemd-rounds from 390M to 360M instructions, about 9.5% of its timed
section (#19686).
