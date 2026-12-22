---
type: perf
---
An argument-less `.join` or `.sum` on a plain `Seq` (`@a.map(*.WHICH).join`, `@xs.grep(...).sum`) now goes straight to the `Seq`'s consumption and the built-in row, instead of first walking about fifteen `CallMethod` probes for receivers a plain `Seq` cannot be. `@a.map(*.WHICH).join` over two elements costs 38.2k instructions instead of 42.8k (#22833). A user override, an augmented row, a wrapped method or a user `^find_method` keeps the full path.
