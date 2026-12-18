# A block or EVAL that declares no routine keeps the resolved routine caches

When a block ends, mutsu puts back the routine tables it saved on entry. It did this, and
dropped every cached name-to-routine resolution, whenever *anything* in the registry had been
written during the block. A call made inside the block can write such unrelated state. An
`EVAL` whose code calls a routine of its caller (Brute-force's `postfix:<!>`) therefore made
every later call re-resolve the routine from scratch, once per `EVAL`. Now the restore runs
only when the routine tables themselves changed.

Part of the EVAL fixed-cost work of #22586 (ADR-22586 D5).
