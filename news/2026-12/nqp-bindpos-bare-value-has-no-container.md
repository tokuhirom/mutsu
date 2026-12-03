# A bare value bound into a list's storage reads back without a container

`nqp::bindpos` into an Array's `$!reified` storage (an `IterationBuffer`)
stored the bare value in the slot, and `nqp::atpos` then promoted the slot to
a fresh Scalar. So the bound value read back as a container. Rakudo binds the
value itself: the slot has no container until something assigns to it.

Hash2Class's lazy `List` objectifies an element on first access. It asks
`nqp::iscont` of the slot and binds the object it builds in its place. Since
the storage became a view of the list's own node (#20091), the second access
saw a container again and passed the object back to the class's constructor.
`t/01-basic.rakutest` died after 9 tests: "expected Associative but got B"
(#20116).

```raku
use nqp;
my @a = 1, 2;
my $r := nqp::getattr(@a, List, '$!reified');
nqp::bindpos($r, 0, "obj");
say nqp::iscont(nqp::atpos($r, 0));   # 0 (before: 1)
```

A bare value bound into an `IterationBuffer` slot now goes into the read-only
holder that an element `BIND-POS` already uses. `nqp::atpos` answers such a
slot with the value it holds. Hash2Class passes all 42 tests again.
