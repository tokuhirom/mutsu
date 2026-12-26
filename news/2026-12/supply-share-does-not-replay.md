# `Supply.share` no longer replays values and ends that went by

`Supply.from-list(1..3).share.tap(&say)` printed the three values. `share` taps
its source at once, so as in rakudo they are gone before anyone taps the shared
Supply, which is live. A tap made after a shared `Supplier` ended no longer gets
its `done`.

`Supply.batch(2)` is refused, as in rakudo: the size is `:elems`.
