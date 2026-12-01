# A `start` body parks at `await` instead of holding a thread (ADR-17790 stage 1)

An `await` on an unresolved promise used to block the OS thread of the `start`
block running it. So every parked `start` cost a thread and a native stack
reservation. 300 parked tasks ran on 303 threads, where rakudo uses 4-8. 3000
of them under `ulimit -v 1500000` exhausted the address space and aborted
(#17790); rakudo finishes them on 13 threads.

Now an `await` in the `start` body's own frame parks the body:

- **Park.** The frame saves its instruction, local slots, operand stack and
  env, then unwinds. The worker is free for other tasks.
- **Resume.** The awaited promise's resolution submits the task again through
  the promise's own subscriber queue (ADR-0105 D2), on whichever worker is
  free. The frame is rebuilt from the saved state and runs the `await` again,
  which now finds the promise resolved.

With this, 300 parked tasks run on 6 threads. The 3000-task reproducer
completes under the 1.5 GB limit, even in a debug build: 8 threads, about
213 MB RSS.

**When a body parks.** Only an `await` the body's own frame executes, on
promises (or lists of them) that are not all resolved yet, parks. Two kinds of
body never park:

- a body whose frame keeps state elsewhere: `let`/`temp` saves, readonly
  marks, phasers, call temporaries;
- a body that holds a `Lock`, which belongs to its thread.

Every other `await` blocks as before. That covers an `await` inside a loop, a
`try`, a nested block or a called routine, and one under the JIT, and those
are ADR-17790's later stages.

The pieces:

- `runtime::start_task` (the task's half);
- `vm::vm_task_park` (the root frame's half);
- a park check at the top of the `await` builtin.

`t/concurrency/parked-await-releases-worker.t` pins the thread count, the
reproducer, and what a parked frame must keep: `$/`, dynamics, `state`,
lexicals across two awaits, a broken promise rethrown at the `await`, and a
200-task await chain.
