# A Seq no longer inherits a dropped Seq's iterator

`Seq.new($iterator)` over a `PredictiveIterator` records the iterator, so that `.tail` can ask it `count-only` and `skip-one` instead of pulling every element. The record was keyed by the Seq's address. Once that Seq was gone, a later Seq built at the same address found the stale iterator, and its `.tail` answered the old sequence's elements. Array::Agnostic's `.tail` answered `8` (the last of an earlier `.keys`) or `Nil`, depending on which calls came before it.

Each record now keeps a weak handle on its Seq, so the address cannot be reused while the record exists, and records of Seqs that are gone are dropped (#20061). The env side key that duplicated the record, with the same flaw, is gone.

Code::Coverable also failed to load: MoarVM::Ops runs `if ... -> $_ { $annotation := $_ }` at BEGIN time and then blesses `$annotation` into a `str` attribute. The bind aliased the name `$_` rather than the container `$_` held, so once the block restored the outer topic the alias read `Any`. `$x := $_` now binds the topic's current container. A `for`/`given` topic still aliases the element or variable it holds. With both fixes, Array::Agnostic, Code::Coverable and Test::Coverage pass, as on rakudo.
