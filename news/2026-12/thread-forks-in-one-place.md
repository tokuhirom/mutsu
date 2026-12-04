# Every thread's interpreter is forked in one place

Each thread of a Raku program runs on its own fork of the interpreter that spawned its work. Those
forks used to be made at about twenty call sites, each followed by its own submit to the worker
pool or its own thread spawn: `start`, `Promise.then`, the live `Supply.delayed`, `.throttle` and
`.stable` workers, `hyper`/`race` batches, act loops, timer cues, `Thread.start` (#20184).

They are now made in one module, `runtime/worker_cue.rs`:

- `cue_on_worker` and its or-reject and joinable forms fork the interpreter and run the work on a
  `$*SCHEDULER` pool worker;
- `fork_for_callback` forks it for a callback a later event runs.

The construction ratchet counts the fork calls, which are all in that module. A `hyper`/`race`
batch whose worker panicked no longer builds a whole interpreter only to fill its error result.

This is the first step of retiring the ratchet into a ban. Next come moving the remaining
dedicated threads (`Thread.start`, the react drive loop, timers) onto scheduler cues and one entry
builder for the program's own interpreter.
