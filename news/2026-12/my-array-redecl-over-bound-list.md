# A `my @x` declaration no longer writes through an earlier variable's bound List

`for 1 { my @p = 3,1,2; @p := @p.sort.List }` followed by `my @p` in another block left the new `@p` as the old List, its three elements reset to `Any`, where rakudo gives an empty Array.

A loop body's locals share the frame's slots by name. `@p.sort.List` carries `@p`'s element cells, so the bound List looks like a bound array slice, and the store for the later declaration wrote its empty value through those cells as a slice assignment would. A declaration now always creates a fresh container, as the closure-side store already did.

ParaSeq's `t/15-ParaIterator.rakutest` died on this (`$iterator.push-all(my @pulled)` received the old List) and now passes (#21568).
