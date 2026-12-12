# ADR-20842: The library alone at the root; binaries, C ABI and wasm in thin outer crates

- **Status**: Accepted
- **Date**: 2026-12-10
- **Deciders**: tokuhirom, Claude
- **Issue**: [#20842](https://github.com/tokuhirom/mutsu/issues/20842)
- **Related**: [#20734](https://github.com/tokuhirom/mutsu/issues/20734) /
  [#20733](https://github.com/tokuhirom/mutsu/pull/20733) (a Rust tool linking mutsu for its
  RakuAST), [#20336](https://github.com/tokuhirom/mutsu/issues/20336) (a C ABI for a Wolfram
  Language binding), [ADR-0065](0065-language-server-targets-ai-agents.md) D7 (the language
  server crate), [ADR-19198](19198-jemalloc-is-the-global-allocator.md) (jemalloc)

## 1. Context

Until this decision mutsu was one package. The root `Cargo.toml` built the interpreter library
(`rlib` and, for wasm-pack, `cdylib`), both shipped binaries (`mutsu`, `mzef`), the link-layout
build script, and the integration tests that run the binary. Its default features were the
shipped binary's: `native`, `jit`, `jemalloc`.

Two requests want mutsu as a library rather than as a command:

- a static-analysis tool (#20734) links mutsu from Rust to read the RakuAST of a file;
- a Wolfram Language binding (#20336) wants to load mutsu in-process through a C ABI, keep a
  session alive across evaluations, and exchange values.

Neither needs the binary's choices: the argument parsing, the process-wide allocator, the
startup link layout, or by default the JIT. With one package, an embedder could only take the
binary's feature set and could not tell "the library" from "what is built from it".

Three facts shape the answer:

- **The internals are still moving** (the interpreter is being restructured). #20336 deferred a
  C ABI for that reason, and the same holds for the Rust API.
- **The maintainer accepts exposing the internals unstably**: an embedder takes the Rust API as
  it is, pins a commit, and does not complain when it changes. Wrapping values in a stable data
  format (JSON) instead was considered and rejected: its overhead is too large for a binding
  that moves values on every call.
- **No crates.io publication is planned**, but it may be requested. crates.io needs every
  dependency published too, and the library's source is ~13.8 MB compressed, over crates.io's
  10 MB default limit.

## 2. Decision

### D1. The root package `mutsu` is the interpreter library and nothing else

It has no binaries and no integration tests. Its Rust API is everything it makes `pub`, and that
API is **not stable**: it changes whenever the interpreter does, without a deprecation path. An
embedder depends on it by git revision. The package description says so.

### D2. What is built from the library lives in thin crates under `crates/`

| Crate | Holds | Status |
| --- | --- | --- |
| `mutsu-cli` | the `mutsu` and `mzef` binaries, `build.rs` (startup text layout, DT_RELR), the integration tests under `tests/` | this decision |
| `mutsu-lsp` | the language server | exists (ADR-0065 D7) |
| a C-ABI crate (`cdylib`) | the C entry points and header for in-process hosts such as Wolfram | when #20336 defines the ABI |
| `mutsu-wasm` | the `wasm_bindgen` entry points, and with them the `cdylib` crate type | landed (§6) |

Each outer crate is a thin layer: it chooses features, owns process-level concerns (the global
allocator, linker arguments, exported symbols) and adapts the library's API to its host. Logic
an outer crate needs from the interpreter goes into the library and is called from there.

The integration tests stay at the repository root's `tests/`, where `src/` and `docs/` quote
their paths; `crates/mutsu-cli/Cargo.toml` declares them by path, because they run the binary
(`CARGO_BIN_EXE_mutsu`).

### D3. The library's default features are empty; each outer crate picks its own

- `mutsu`: `default = []`. `native`, `jit`, `wasm`, `alloc-stats` and the FFI features stay
  library features.
- `mutsu-cli`: `default = ["native", "jit", "jemalloc"]`, with `native`, `jit` and
  `alloc-stats` forwarding to the library's features of the same name. `jemalloc` moves here:
  the global allocator is the binary's choice (it already lived in `main.rs`).
- `mutsu-lsp` asks for `native` and `jit` explicitly, so it keeps sharing the library artifact
  the CLI build produces.

The workspace's `default-members` are the library and `mutsu-cli`, so a bare `cargo build` /
`cargo test` at the root still builds the library, its unit tests, both binaries and the
integration tests, with the CLI's features unified onto the library. Commands that are about
the library alone (the wasm32 clippy pass, Miri) select it with `-p mutsu`.

### D4. One version for the library and the binaries

`[workspace.package] version` is inherited by both, so the release bump stays one line and
`mutsu --version` reports the release. `mutsu-lsp` keeps its own version. Splitting the
library's version from the release (e.g. `0.x` for an unstable API) is left open (§5).

### D5. Publication is decided when it is requested

If crates.io publication is requested, the library has to fit the size limit: ask crates.io for
a raised limit, or split the parser side (`ast`, `parser`, `rakuast`, ~210k lines) into its own
crate (`mutsu-syntax`). Which one is decided then. The layering ratchet
(`scripts/layer-deps-baseline.txt`, #10779) already keeps the lower layers from naming the upper
ones, which such a split needs.

## 3. Consequences

- An embedder gets the library without the binary's choices: no JIT, no FFI stack and no
  jemalloc unless it asks for them.
- A C ABI (#20336) or a wasm crate is one new thin crate, not a change to the library package.
- Paths moved: `src/main.rs`, `src/cli_options.rs` and `src/bin/mzef.rs` are now under
  `crates/mutsu-cli/src/`, and `build.rs` is `crates/mutsu-cli/build.rs`. `linker/` and `tests/`
  stay at the root. Binary output paths (`target/{debug,release}/mutsu`) do not change.
- `cargo test -p mutsu` on its own builds the library with no features. That is the embedder's
  view, not the configuration CI tests; CI tests through the default members.
- The release bump syncs two `Cargo.lock` entries (`mutsu`, `mutsu-cli`).

## 4. Alternatives considered

- **Keep one package and narrow `pub`.** Cheap, but the binary's feature set and process-level
  choices stay the library's defaults, and a C ABI or wasm entry points keep accumulating in
  `src/lib.rs`.
- **A stable facade crate over an unstable core** (a small `fn(&str) -> String` API with a
  versioned JSON schema). Rejected: the maintainer accepts exposing the internals unstably,
  and a data-format boundary costs too much for a value-heavy binding such as Wolfram's.
- **Move the library to `crates/mutsu` and keep the binary at the root.** It would put the
  binary's `build.rs` back at the root, but would move every `src/` path quoted throughout
  `docs/`, `scripts/`, the ratchet baselines and the issues.
- **Split the parser side now.** It is the larger gain for publication and build parallelism,
  but nothing requires it yet, and the restructuring in progress would make it a moving target.

## 5. Open questions

- Whether the library gets its own `0.x` version, separate from the release, to signal an
  unstable API.
- ~~When the wasm slice lands, whether the library still needs `cdylib` (only wasm-pack does).~~
  It does not: §6.

## 6. Implementation note: the wasm slice (2026-12-12)

`crates/mutsu-wasm` holds `evaluate` and `Repl`, the `wasm_bindgen` exports that were in
`src/lib.rs`, and the `cdylib` crate type; the library is an `rlib` only. Following D2, the
session logic `Repl` needs (an interpreter kept across lines, the line buffer, collecting a
block's output) moved into the library as `mutsu::repl_session::ReplSession`, so the wasm crate
only converts to JavaScript (a JSON string per step) and a C-ABI crate can wrap the same session.
The library's `wasm` feature keeps only `wasm-bindgen`, for the JS clock bridge in
`thread_compat`; `console_error_panic_hook` moved to the wasm crate.
`scripts/build-npm-package.sh` builds it with `wasm-pack build crates/mutsu-wasm --out-name mutsu`,
so the package's file names (`mutsu.js`, `mutsu_bg.wasm`) do not change, and the wasm32 clippy
pass lints `-p mutsu-wasm`.
