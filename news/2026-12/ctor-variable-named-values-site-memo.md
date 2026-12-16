# `C.new(x => $var)` replays the construction site memo

A constructor call whose named values are variables (`Point.new(x => $_, y => $_ * 2)`) passes
them lazily, and that route asked every class-level question on each call: whether the
construction lane still holds the class, whether its construction runs any user code, and which
kernel serves the key set. A call whose values are all plain expressions already kept those
answers in a per-site memo. The variable route now uses the same memo, which also records
whether the class's construction runs any user code.

The `method-call` benchmark's loop drops from about 7,650 to 6,630 instructions per iteration.
