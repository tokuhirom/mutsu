# A fresh `IterationBuffer` and a List's storage hold bare values

`nqp::atpos` on an `IterationBuffer` handed every slot out as a container. That
is right for an Array's storage, whose elements are Scalars: a slot reads as
the element's container, the one `@a[$i].VAR` gives. It is wrong for a buffer
`nqp::create(IterationBuffer)` makes, for a List's storage, and for an Array
bound over a fresh buffer. Those hold the values themselves, as on rakudo
(#20121).

```raku
use nqp;
my $b := nqp::create(IterationBuffer);
nqp::push($b, 5);
say nqp::iscont(nqp::atpos($b, 0));   # 0 (before: 1)
my $l = List.new(1, 2);
say nqp::iscont(nqp::atpos(nqp::getattr(nqp::decont($l), List, '$!reified'), 0));   # 0 (before: 1)
```

A storage node now records whether its elements are bare. A fresh buffer is
bare, and so is a node read through a List. An Array bound over a buffer takes
the buffer's kind, and `nqp::clone` keeps it. An Array's own storage still
reads as its Scalars. `nqp::push` stays O(1) and allocates nothing per element.
