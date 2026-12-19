# Specializing tier: method calls in compiled bodies, and frames that continue them

ADR-22739 stage S3's core. A compiled body of the specializing tier may now
call methods: a call with positional arguments, or a private `self!m(...)`,
goes through its call site's plan, as the interpreter's site cache replays
it. The body's buffered attribute stores are committed before its first call.

After a call, an op the body cannot run no longer reruns the method: the run
*stops*, and the frame the call would have used (the slot frame or the lean
frame) continues the body from that op, seeded with the body's `my` values
and value stack (`SpecResume`). A callee that leaves writebacks for its
caller also hands the body to its frame. A body that calls pushes a
routine-stack entry, so a callee's backtrace names the calling method.

`MUTSU_SPEC_STRESS=1` stops every compiled body right after its first effect,
so each one continues on a frame; the whole `t/` suite passes that way.
`MUTSU_SPEC_TIER=why` reports each body the tier declines and the op that
stopped it.

A method that calls a private method and another object's setter went from
39.1k to 19.3k instructions per call.
