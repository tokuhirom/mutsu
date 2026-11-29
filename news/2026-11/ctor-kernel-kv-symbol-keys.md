# The construction kernel matches Pair-free keys by symbol

`Dog.new(name => "Rex", legs => 4, breed => "Lab")` reaches the construction
kernel (ADR-19399) through the Pair-free kv lane, which hands over the call's
named-argument keys as interned symbols. The kernel still matched them
against its memoized key set as text, converting each symbol back to a string
and comparing bytes: about 360 instructions per construction for three keys.
A kernel's key set now keeps each key's symbol beside its text, so a
Pair-free call matches by integer compare. Calls with real Pairs still
compare text.

Each provided value also went through the general per-value path:
decontainerize, the Proxy, `Nil`, Seq, lazy-list and Junction checks, and the
`$` store's itemization. A built-in scalar (`Int`, `Num`, `Str`, `Bool`,
`Rat`, `FatRat`, `Complex`, recognized from the NaN-box tag alone) is none of
those things and itemizes to itself, so it now goes straight to the
attribute's type and definedness checks. The kv lane also stopped asking the
class-level kernel verdict twice per call, and fetches the lane's plan with
the same two probes that validate it.

Measured under callgrind on a profiling build, warm:

- a `Dog.new` with three named arguments: 7,150 → 6,409 instructions per loop
  iteration (the construction kernel itself: 1,704 → 1,048);
- `benchmarks/bench-class.raku` with `BENCH_DET=1`: 165.8M → 159.6M
  instructions (−3.75%).
