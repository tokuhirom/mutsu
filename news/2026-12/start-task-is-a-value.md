# A `start` block's pool task is a value (ADR-17790 stage 0)

ADR-17790 decided that a `start` parked in `await` should release its worker,
not hold an OS thread. Its first stage changes no behaviour. It prepares the
two things the later stages need.

The pool task that `start` / `Promise.start` submits used to be a closure that
captured the block's interpreter, the block and the promise as locals. It is
now a `StartTask` value (`src/runtime/start_task.rs`) that owns them, and
running it is a method call. When a body can park, the parked state is that
value, handed to whichever worker resumes it.

`t/concurrency/parked-await-releases-worker.t` pins the target. Two of its
cases are TODO until stage 1: 300 parked tasks holding fewer than 64 threads,
and the #17790 reproducer (3000 parked tasks under `ulimit -v 1500000`). Five
cases already pass and guard what must not change: parking past the thread
limit, lexicals and output across two awaits, a broken promise rethrown at the
`await`, an `await` in a loop, a `try` or a sub (which keeps blocking), and an
`await` under a held `Lock`.
