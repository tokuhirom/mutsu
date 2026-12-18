# A Supplier's tap callbacks run one thread at a time

`Supplier.Supply` is serial in rakudo: when several threads emit into one
Supplier, its `.tap` callback still runs one call at a time. mutsu gave this
guarantee only to `.act`, so two `start` blocks could run a tap callback
concurrently and race on whatever it touched (Mux's demux tap ran its `is`
twice with the same test number). `.tap` now holds the same per-supplier lock.
