# Kind predicates answer from the NaN-box word

ADR-22594 slice 1. Predicates that only ask which kind a value is (`is_range`,
`is_match_instance`'s instance test, `isa` checks for `SetHash`/`BagHash`/`MixHash`/`Capture`/
`Map`/`Stringy`/`Match`, the `with_*_mut` guards, `param_copy`, the `ContainerRef`/`HashEntryRef`
tests in `eqv`) no longer build a full `ValueView` through the out-of-line `view_kind` jump table.
They test the word's tag against a constant kind set (`word_kind_in_mask`) instead. A unit test
checks each new probe against the view over one sample of every variant.

`scripts/nanbox-cost-split.py` reads a callgrind profile and prints the tag-decode and
refcount/drop shares that ADR-22594's close condition is stated in.
