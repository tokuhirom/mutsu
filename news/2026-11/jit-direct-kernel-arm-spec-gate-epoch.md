# JIT method-site arms take a direct kernel path behind one gate epoch

A JIT method-site arm (ADR-19537 S2/S3) used to re-ask about a dozen process-wide latches on every
call before it ran a leaf method kernel: a user `^find_method` (twice), a wrapped routine (three
times, once behind a lock), the shared-variable dirty set (behind a lock), a user infix operator,
the slot frame's local-read and `&return` latches, and more. None of them changes between two calls
unless the program does something rare.

They now fold into one monotonic word, the spec gate epoch (`src/spec_gate.rs`, ADR-19537 amendment
§D2a). Each latch increments it when it goes from clear to set. An arm reads the word before it
finds the latches clear when it is built, and a call whose epoch is unchanged checks only the
interpreter's own flags, the two registry generations and the argument checks before it runs the
kernel. The plan's static admission and the method's wrap state are decided at build time, and the
kernel's plain `Int`/`Num`/`Str` result skips HLL-izing. Debug builds re-ask every folded latch on
each direct call, so a latch that moves without recording it fails the tests.

Callgrind, profiling build, same box: bench-class (BENCH_DET) 170.73M → 165.42M Ir (-3.1%),
method-call 125.21M → 122.10M Ir (-2.5%). The single word is also what a later loop-level guard
can hoist.
