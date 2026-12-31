# `Lock::Async.protect` waits for its lock through `$*AWAITER`

`Lock::Async.protect` blocked its thread for the lock even when the program had
bound an awaiter of its own to `$*AWAITER`. It now asks that awaiter to await the
promise of `.lock`, as rakudo does, also when the lock is free;
`protect-or-queue-on-recursion` asks it only when the lock is held. A `Lock`
blocks its thread as before, and so does a `Lock::Async` without such an
awaiter.

The end of a `protect` now also hands the lock to a `.lock` promise that waits
for it. Before, that promise stayed planned unless `.unlock` was called.

Test: `t/concurrency/thread-lock/lock-async-asks-awaiter.t`.
