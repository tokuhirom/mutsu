# `@a[f]»++` evaluates its subscript once

A hyper `»++` or `»--` over a subscript evaluated the subscript twice, so
`@a[$i++]»++` stepped the wrong element. It now steps the containers the
subscript names. A slice answers a List of the old values, and one element that
is an Array or a Hash answers that Array or Hash, as in rakudo. A single plain
value (`$x»++`) has no container to step and is refused.

The subscripts of the targets of a list assignment run from left to right,
before the right side: `(@a[f 1][f 2], my $x) = f(3), f(4)` calls `f` with 1, 2,
3 and 4 in that order.
