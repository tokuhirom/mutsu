# A Seq no longer inherits a dropped Seq's iterator

`Seq.new($iterator)` over a `PredictiveIterator` records the iterator, so that `.tail` can ask it `count-only` and `skip-one` instead of pulling every element. The record was keyed by the Seq's address. Once that Seq was gone, a later Seq built at the same address found the stale iterator, and its `.tail` answered the old sequence's elements. Array::Agnostic's `.tail` answered `8` (the last of an earlier `.keys`) or `Nil`, depending on which calls came before it.

Each record now keeps a weak handle on its Seq, so the address cannot be reused while the record exists, and records of Seqs that are gone are dropped (#20061). The env side key that duplicated the record, with the same flaw, is gone.
