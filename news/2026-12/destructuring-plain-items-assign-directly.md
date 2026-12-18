# `my ($x, $y) = ($a, $b)` costs about what two scalar `my`s cost

A destructuring declaration whose right-hand side is a list of plain items
(`my ($x, $y) = ($a, $b)`), or a ternary of two such lists
(`my ($top, $rest) = $a.key <= $b.key ?? ($a, $b) !! ($b, $a)`), used to call a
helper by name, list-assign the result into a hidden staging array, and read
each target back out of it with a subscript. It now assigns each item straight
into its target; for a ternary, the condition is evaluated once and picks the
branch whose items are assigned.

An item counts as plain when it is a literal, a scalar variable that is not
one of the targets, an element read (`@a[0]`), or an infix of those, and every
target is an untyped `$` variable. Every other shape (a call or method call
that might return a `Slip`, a slurpy `@rest`, typed targets) keeps the general
path.

In a method called 100,000 times (callgrind, profiling build):

| body | before | after |
|---|---:|---:|
| `my $x = $a; my $y = $b` | 12.9k Ir/call | 12.9k |
| `my ($x, $y) = ($a, $b)` | 44.7k | 13.8k |
| `my ($x, $y) = $a < $b ?? ($a, $b) !! ($b, $a)` | 44.9k | 13.9k |

A LeftistHeap (the priority queue behind Graph's shortest paths) runs in the
same instruction count as its hand-rewritten two-scalar version, 22% fewer
than before (#22591).
