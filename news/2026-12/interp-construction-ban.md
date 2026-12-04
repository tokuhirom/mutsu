# Building an interpreter is banned outside two files

`make check-interp-construction` is now a ban, not a ratchet. Only two files
may construct an `Interpreter`:

- `src/runtime/entry_builder.rs`, the one builder of a process entry's
  interpreter;
- `src/runtime/worker_cue.rs`, the one place that forks the interpreter for
  work another thread runs.

The per-file allowlist, `scripts/interp-construction-allowlist.txt`, is gone.

This finishes #20184. Before it, about thirty files across the runtime each
built or forked an interpreter their own way. The thread forks were gathered
into a cue on the `$*SCHEDULER` pool, the react drive loop moved onto that pool,
and every entry point went through one builder. Only then could the ratchet
close.
