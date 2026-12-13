# A light call's caller frame is a stub until something reads it

A program that loads `Test` makes every light call record the frame it is
called from, so that a `callframe(N)` further in still counts that frame
(#20514). When no code reads deeper frames by name, that record was still a
full caller-frame entry: an `Env` handle cloned and dropped, a ~250-byte struct
built and copied into the stack, on every call (#7565).

Now, on that path, the light call pushes a small stub beside the entries
instead (ADR-7565). Only the `callframe` walk rebuilds it into an entry. The
stub stores no env: the walk recovers the caller's env from the live chain, at
the depth the stub recorded. A light call's callee env is the caller's env or
a child of it. A full call in between records its own caller's env in its
entry. Panic recovery truncates the stubs together with the entries.

On #7565's loop (callgrind slope over 200→1000 iterations, JIT and GC off,
profiling build, both sides warm) the `use Test` tax went from 2,210 to 1,412
instructions per iteration, 5.29% → 3.38% of the import-free floor. Pinned
by `t/vm/frames/light-caller-frame-stub.t`.
