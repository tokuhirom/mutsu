# The binaries move to `crates/mutsu-cli`; the library's default features are empty

The root package `mutsu` is now the interpreter library alone (ADR-20842). The `mutsu` and
`mzef` binaries, their `build.rs` (the startup text layout and DT_RELR packing) and the
integration tests under `tests/` belong to a new workspace crate, `crates/mutsu-cli`.

The library's default features are now empty. The CLI crate turns on what a shipped binary
wants (`native`, `jit`, `jemalloc`), and `jemalloc`, the process's global allocator, is now a
feature of the CLI crate only. A Rust tool that links mutsu as a library, such as a complexity
analyzer reading RakuAST (#20734), no longer inherits the binary's JIT, FFI stack and allocator.
A C-ABI crate for in-process hosts (#20336) and a `mutsu-wasm` crate can each be added later as
one more thin crate.

Nothing changes for day-to-day work: `cargo build` and `cargo test` at the root build and test
the library and both binaries, as before, and the binaries are still
`target/{debug,release}/mutsu` and `mzef`. The library's Rust API is explicitly unstable.
