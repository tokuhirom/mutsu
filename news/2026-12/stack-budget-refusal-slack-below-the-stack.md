# The thread-refusal test keeps its slack below the smallest stack

`t/concurrency/thread-lock/thread-pool-stack-budget.t` checks that a thread
the OS refuses becomes a catchable `X::AdHoc`. To make that happen, the child
lowers its own `RLIMIT_AS` to its current size plus a slack that should leave
no room for a thread stack. The slack was 3000 KiB, calibrated when the
smallest worker stack was 4 MiB. ADR-17392 lowered that stack to 2 MiB in a
release build.

After that change the test passed only when the child had already used about
1 MiB more by the time it spawned, which loading NativeCall from a warm precomp
cache happened to do. When NativeCall was compiled in-process instead (a cold
cache, or the nightly precomp-verify job's `MUTSU_PRECOMP_VERIFY=1`), the
2 MiB stack fit. The worker was created, its first allocation found no room
for a malloc arena, and the child aborted. That failure was deterministic in
those modes.

The slack is now 1500 KiB, below the stack mapping. The test passes with a
warm cache, a cold cache and under precomp verify, including 10 runs under CPU
contention.
