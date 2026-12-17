# `mutsu::embed`: run Raku from Rust, with the core modules built in

`mutsu` now has a supported embedding API (ADR-22524 slice 4): `mutsu::embed`.

```rust
use mutsu::embed::{Raku, RakuValue};

let mut raku = Raku::builder().build();
let out = raku.run("sub double($x) { $x * 2 }; say double(21)")?;
assert_eq!(out.stdout, "42\n");
assert_eq!(raku.call("double", &[RakuValue::Int(5)])?, RakuValue::Int(10));
```

- `Raku::builder()` sets the program's arguments and name, `-I`-style module directories,
  streamed or collected output, on-disk module precompilation (off unless asked for, so an
  embedder writes no files) and a stack guard for the thread that runs it.
- `Raku::run`, `run_file` and `call` keep the interpreter's state between calls. Values cross
  the boundary as the plain `RakuValue` enum; anything without a plain form comes back as
  `Other` with its type name and `.raku`.
- Errors carry a kind (compile, runtime, argument), the Raku exception's type name and
  position, and the output the run produced before it failed. `exit` ends the run, not the
  host process.
- `mutsu::embed::check` reports a program's diagnostics without running any of it.

`use Test` and `use NativeCall` work with no files on disk: `modules/Rakudo-Core` is compiled
into the crate and searched where the bundled batteries sit in the search order. The other
bundled distributions stay on disk; `RakuBuilder::bundle_dir` names them. An embedder never
picks up a bundle through `MUTSU_BUNDLE_DIR` or the executable's location. The `mutsu` binary
still reads its on-disk `Rakudo-Core`, so precompilation keeps keying the core modules by
their files until the publication slice settles the key of a built-in module.

Everything else `mutsu` exports is now `#[doc(hidden)]`: it serves mutsu's own binaries and
may change in any release. `examples/embed.rs` and `tests/embed_api.rs` use only
`mutsu::embed`.
