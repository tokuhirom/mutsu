# Light calls no longer copy the caller's locals in every program that loads Test

Loading `Test` latches the "something reads its caller's frame" flag, because `Test` uses
`CALLER::`. From then on, every light call pushed a caller-frame entry. Each push also copied
the calling frame's slot-only locals into a fresh env overlay (`flush_calling_frame_slots` →
`open_block_tier` + `insert_sym`), so the hot loops of every test file paid for it (#7565).

A reader of the immediate caller is never a light call, so a light call's entry is only ever a
*deeper* frame to a reader. A new compile latch, `DEEP_CALLER_READ_SEEN`, is set by the two kinds
of reader that reach past the immediate caller and do not already latch the non-`EVAL` reflective
flag: `nqp::getlexcaller` / `nqp::bindlexdyn` (they walk every caller frame) and the 6.e
`CALLERS::<$x>`. While neither flag is set, a light call pushes its entry without the copy. The
entry is marked `flush_deferred`, and `callframe(N)` copies the locals from the still-live frame
when it builds that frame's `.my`. The latch is recorded with the module bytecode cache's other
compile latches.

On #7565's loop (callgrind slope, `MUTSU_JIT=off MUTSU_GC=off`, profiling build), the `use Test`
tax drops from 10,628 to 6,854 Ir per iteration (23.8% → 15.3% of the 44.5k floor). The
import-free floor is unchanged. The rest of the tax is the env-size cost of the ~60 imported
names (ADR-0092 / ADR-14633 territory), so the issue stays open.
