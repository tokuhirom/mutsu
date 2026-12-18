# A C ABI for embedding mutsu

mutsu can now be linked into any program that can call C (ADR-20336). `cargo build -p
mutsu-capi --release` builds `libmutsu_capi` (shared and static), and
`crates/mutsu-capi/include/mutsu.h` declares the interface. Its main parts:

- `mutsu_new`, then `mutsu_eval` (REPL-style, returns the last value), `mutsu_run` (a whole
  program) and `mutsu_call` (a routine);
- values as owned copies with a kind and one getter per kind, plus constructors for
  arguments;
- an output callback or collected stdout/stderr, and `$*IN` from a string;
- structured errors (kind, message, exception type, line);
- panics caught at every entry point;
- an optional dedicated stack thread, so deep recursion stays catchable;
- several interpreters per process.

It wraps `mutsu::embed` only. A C program that calls every function runs in the crate's
tests, and a symbol check keeps the header and the exports in step. See
`docs/embedding-c.md`. Host-language bindings, such as a Wolfram Language package
(#20336), can be built on it.

Also fixed: after a program called `exit`, the next `Raku::eval` on the same interpreter
returned the exited program's leftover value instead of its own.
