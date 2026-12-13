# One atomic variable no longer turns every slot method frame off

A slot method frame (ADR-18393) checked on every call that no local-read spoiler had ever been
recorded in the process and that this interpreter had never seen an atomic variable. One
`my atomicint` anywhere in the program (Cro's `cas` counters, a test's hit counter) therefore sent
every later method call back to the ordinary lean frame with its `Env` overlay.

The entry check now uses the per-name form that the interpreter's own `GetLocal` fast path and the
rw / `|c` argument bind already use (#20949): the name-independent latch, plus "could any of this
method's own slots be atomic?". The plan answers that from a mask of the method's slot names built
once, so a call pays a few word loads and no hashing. An attribute slot (`$!x`) is entered under
its bare name too, the spelling an `atomicint` attribute could be registered under.

`$o.m($_)` in a loop, with one `my atomicint` declared elsewhere in the file (callgrind, profiling
build, warm, slope 1,000 → 3,000 iterations): 12.9k → 5.8k Ir per iteration. The same loop without
the atomic is unchanged (5.35k → 5.36k). `t/concurrency/thread-lock/slot-frame-atomic-elsewhere.t` pins the
answers, including an `atomicint` attribute and a parameter spelled like the atomic (#19693 item 3).
