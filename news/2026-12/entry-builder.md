# One builder for a process entry's interpreter

Every process entry now builds its interpreter through
`Interpreter::for_entry(Entry::...)` (`src/runtime/entry_builder.rs`): the
`mutsu` binary, the REPL, `--doc`'s `DOC INIT` blocks and the library API.
Each entry's setup (immediate stdout, adopting a worker's `exit`, the `<repl>`
program path) lives in that one place instead of at each call site.

With the thread forks already gathered in `worker_cue.rs`, the
interpreter-construction allowlist is down to those two runtime files
(#20184). The next step turns the allowlist into a ban.
