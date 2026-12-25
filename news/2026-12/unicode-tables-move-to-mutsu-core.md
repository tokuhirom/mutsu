# The Unicode property code lives in `mutsu-core`, and the package holds no tests

The packaged `mutsu` crate was at 8.96 MiB of the 9 MiB `make check-package-size` allows.
The Unicode properties behind `uniprop`, `unimatch` and `uniname` need no interpreter, so they
moved from `src/builtins` to `crates/mutsu-core/src/builtins` (ADR-22524 D7/D8), with the index
of Rakudo's method tables. The archive also leaves out the files only `cargo test` compiles.
The limit is unchanged, and so is what the interpreter does.

`make check-package-size` now finds the archives when `CARGO_TARGET_DIR` is set, never measures
one of an earlier run, and refuses an `include` list that leaves out a source a normal build
needs.
