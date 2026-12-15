# A block with a `sub` no longer writes into another binding at entry

A bare block that declares a `sub` resets its own `my $x` variables when it
is entered, so the hoisted sub sees them undefined. The reset stored through
whatever the slot held: an outer `my $a := 1` (when the block declares its
own `my $a`), or the readonly binding a sibling scope's `my $c := "lit"` left.
That died with "Cannot assign to an immutable value". The reset now replaces
the block's own slot only (RakuPM's t/builder-quote.t).
