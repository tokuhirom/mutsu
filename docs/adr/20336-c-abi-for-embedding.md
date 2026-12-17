# ADR-20336: A C ABI for embedding mutsu (`libmutsu` and `mutsu.h`)

- **Status**: Accepted (tokuhirom, 2026-12-18)
- **Date**: 2026-12-18
- **Deciders**: tokuhirom, Claude
- **Issue**: [#20336](https://github.com/tokuhirom/mutsu/issues/20336)
- **Related**: [ADR-22524](22524-evaluator-split-from-core-and-compiler-crates.md) D8/D9
  (`mutsu::embed`, the only semver surface), [ADR-22566](22566-evaluator-split-prims-and-vm-crates.md)
  (a later crate split, not yet started; does not affect this ADR), [ADR-20842](20842-crate-layout-library-and-thin-outer-crates.md)
  (thin outer crates)

## 1. Context

#20336 (Anton Antonov) asks for a binding that lets the Wolfram Language drive mutsu, as
RakuppLink drives raku++. raku++ does this with **no compiled glue**: it ships `librakupp`, a
shared library with a C ABI (`rakupp.h`: `rk_new`, `rk_eval`, `rk_free`, typed value getters),
and the Wolfram package loads it with `ForeignFunctionLoad` (the Wolfram FFI, 13.3+). The
maintainer answered on 2026-12-06 that mutsu would define a C ABI for embedding once the
internals settled. On 2026-12-18 JST the maintainer asked for the C ABI to be built now; the
Wolfram package itself is written by its requester, not here.

What exists today:

- `mutsu::embed` (ADR-22524 D9) is the supported Rust embedding API. It provides `Raku::builder()`,
  `Raku::run` / `run_file` (an `Output` with collected stdout and stderr), `Raku::call(name, &[RakuValue])`,
  the plain `RakuValue` enum, `Error` (kind, message, type, line, column) and `check`. A `Raku` is
  `Send`, not `Sync`. Several of them live in one process: `tests/embed_api.rs` runs its cases on
  parallel test threads.
- The only `cdylib` in the workspace is `mutsu-wasm`. Nothing exports `extern "C"` symbols.
- `embed` cannot yet hand back **the value of an evaluated expression**. `run` returns output,
  and `call` needs a declared routine. That value is the first thing an FFI host wants
  (`rk_eval(rk, "(1..10).grep(*.is-prime).sum", &v)`). The REPL already computes it
  (`repl_core`).

## 2. Decision

### D1. A new thin crate, `crates/mutsu-capi`, on top of `mutsu::embed` only

`mutsu-capi` builds `libmutsu` as a `cdylib` (`.so` / `.dylib` / `.dll`) and a `staticlib`. It
depends on `mutsu` **through `mutsu::embed` and nothing else**, the same rule an outside
embedder follows. With today's crate layout, `mutsu` is the top library crate, and
`mutsu-capi` sits beside `mutsu-cli`, `mutsu-wasm` and `mutsu-lsp` outside it:

```
mutsu-core ← mutsu-syntax / mutsu-compiler … ← mutsu (embed)
                                                  ↑
                          mutsu-cli / mutsu-wasm / mutsu-lsp / mutsu-capi
```

If the evaluator is later split further (ADR-22566, accepted but deferred), this crate is not
affected: its only import path is `mutsu::embed`. It is a workspace member, but not a default
member: `cargo build -p mutsu-capi` builds it, and CI builds and tests it. It is not published
to crates.io. Its product is the library and the header, not a Rust API.

### D2. The header is written by hand and checked

`crates/mutsu-capi/include/mutsu.h` is the contract. It is written by hand, so its comments are
the documentation, as `rakupp.h` is. A test keeps the header and the exports in step:

- a C program that includes the header and calls every function, compiled and linked against
  the built library (`cc`, skipped where no C compiler exists);
- a symbol check that the library exports exactly the `mutsu_*` names the header declares.

`cbindgen` is not used. Generated output would make the Rust signatures the contract, and the
point of the header is that it is not allowed to drift.

### D3. The surface

All names carry the `mutsu_` prefix. Strings are UTF-8 and NUL-terminated going in. Going out,
a string comes as a pointer plus a length, because Raku strings may contain NUL. The functions
fall into the groups below; every one taking an interpreter returns a status unless noted.

**Lifetime.**

- `MutsuInterp* mutsu_new(const MutsuConfig*)`
- `void mutsu_free(MutsuInterp*)`
- `const char* mutsu_version(void)`
- `uint32_t mutsu_abi_version(void)`

**Running code.**

- `int mutsu_eval(MutsuInterp*, const char* src, MutsuValue** out)` evaluates `src` in the
  interpreter's mainline scope and returns the value of the last statement. State persists: a
  `my $x = 41` followed by an eval of `$x + 1` gives 42, as in the REPL.
- `int mutsu_eval_file(MutsuInterp*, const char* path, MutsuValue** out)` does the same for a
  file. The path becomes `$*PROGRAM-NAME` and `$?FILE`.
- `int mutsu_run(MutsuInterp*, const char* src, const char* file_name, int* exit_code)` runs
  `src` as a whole program, with `MAIN`, phasers and `exit`. Errors are reported as the CLI
  reports them, to the output sink.
- `int mutsu_call(MutsuInterp*, const char* name, MutsuValue* const* args, size_t n, MutsuValue** out)`
  is `Raku::call`.

**Output and input.**

- `void mutsu_set_output(MutsuInterp*, MutsuOutputFn fn, void* userdata)` streams stdout and
  stderr to a callback (`text`, `len`, `is_err`).
- When no callback is set, output is collected per call and read back with
  `mutsu_last_stdout` / `mutsu_last_stderr`. These are borrowed and valid until the next call on
  that interpreter.
- `void mutsu_set_input(MutsuInterp*, const char* text, size_t len)` makes `$*IN` read `text`
  and then reach EOF.

**Errors.**

- `const char* mutsu_last_error(MutsuInterp*)`
- `int mutsu_last_error_kind(MutsuInterp*)`
- `const char* mutsu_last_error_type(MutsuInterp*)`
- `int mutsu_last_error_line(MutsuInterp*)` and `int mutsu_last_error_column(MutsuInterp*)`

All of these are borrowed and valid until the next call on that interpreter.

**Values.**

- `int mutsu_value_kind(const MutsuValue*)` returns `MUTSU_NIL`, `MUTSU_BOOL`, `MUTSU_INT`,
  `MUTSU_BIGINT`, `MUTSU_NUM`, `MUTSU_RAT`, `MUTSU_STR`, `MUTSU_LIST`, `MUTSU_HASH` or
  `MUTSU_OTHER`. These are `RakuValue`'s variants one to one.
- There is one getter per kind: `mutsu_value_bool`, `_int`, `_num`, `_rat` (numerator and
  denominator), `_str` (pointer and length), `_bigint` (decimal string), `_list_len` /
  `_list_at`, `_hash_len` / `_hash_key_at` / `_hash_value_at`, and `_other_type`.
- `mutsu_value_raku` gives any value's `.raku`, which is the simplest way for a host such as
  Wolfram to read an arbitrary result.
- One constructor per kind builds arguments: `mutsu_value_new_int`, `_new_str`, …, and
  `_new_list` / `_new_hash`, which take ownership of their element values.
- `void mutsu_value_free(MutsuValue*)` frees a value.

### D4. Values are owned copies, freed by the host

A `MutsuValue*` is a heap copy of a `RakuValue`. The host owns every value it receives and
frees it with `mutsu_value_free`. A value stays valid across later evaluations and after the
interpreter is freed. A value from `_list_at` or `_hash_value_at` is borrowed from its parent
and is not freed separately.

This is simpler than raku++'s "valid until the next `rk_eval`, unless rooted". Since `embed`
already converts every value out of the interpreter (no NaN-boxed `Value` crosses, ADR-22524
D8), there is nothing to root. A live object handle (calling methods on a Raku object kept in
the interpreter) is out of scope here (§5).

### D5. Errors never unwind into the host

Every exported function runs its body under `std::panic::catch_unwind`. Statuses are
`MUTSU_OK` (0), `MUTSU_ERROR` (1: the code failed to compile or threw) and `MUTSU_FATAL` (2: a
null argument, invalid UTF-8, a panic inside mutsu, or allocation failure).

- After `MUTSU_FATAL` from a panic, the interpreter is poisoned. Every later call on it returns
  `MUTSU_FATAL` until `mutsu_free`.
- A `MutsuValue*` out-parameter is set to NULL on any failure.
- `exit` in Raku ends the run, never the host process (`embed` already guarantees this).

### D6. Threads and instances

- An interpreter is used from **one thread at a time**, but may move between threads (`Raku`
  is `Send`). Calling one interpreter concurrently from two threads is undefined, and the
  header says so.
- Several interpreters may live in one process at once, as `embed` allows today. Unlike
  raku++, which refuses a second one, mutsu does not. A test runs two interpreters on two
  threads concurrently.
- Raku code inside an interpreter may still start its own threads (`start`, `hyper`).

### D7. Configuration grows without breaking

`MutsuConfig` begins with `uint32_t size`, which the host sets to `sizeof(MutsuConfig)`. Fields
added later are read only when `size` covers them. A NULL config means every field off. The
first fields are those of `RakuBuilder`:

- `stack_size`, which runs Raku on a thread with that stack, so deep recursion reaches mutsu's
  guard and not the native stack's end. The header recommends it for hosts on a small or
  unknown stack.
- `lib_paths`, which adds `-I` paths (a NULL-terminated array).
- `bundle_dir`.
- `precompile_modules`, which is off by default, so a host gets no files written.
- `args` and `program_name`.

`mutsu_abi_version()` and `MUTSU_ABI_VERSION` start at 1. They are bumped on any change to
`mutsu.h` that is not purely additive. A host compares the two at load time.

### D8. `mutsu::embed` gains what the C ABI needs

These additions are semver-additive and go in the first slice:

- `Raku::eval(&mut self, src) -> Result<RakuValue, Error>` returns the value of the last
  statement. It is built on the REPL's last-value path, so it behaves the same as the REPL.
- An output sink, `RakuBuilder::output(impl FnMut(&str, bool))`, where the boolean marks
  stderr.
- `Raku::set_input(text)`.

The C ABI is then a mechanical wrapper. No ABI function reaches past `mutsu::embed`.

### D9. Distribution

- The release tarballs gain `libmutsu` (for the platform) and `mutsu.h` under `lib/` and
  `include/`.
- This touches `.github/workflows` (CODEOWNERS), so it is its own slice and waits for the
  maintainer's approval, as such changes always do.
- Until then, `cargo build -p mutsu-capi --release` builds the library from source. The header
  is installed by copying it.

## 3. Slices

1. **`embed` additions** (D8): `Raku::eval`, the output sink and `set_input`, each with tests
   in `tests/embed_api.rs`.
2. **`mutsu-capi`** (D1 to D7): the crate, `mutsu.h`, the C test program, the symbol check, the
   two-interpreter concurrency test, CI build and test, and a short `docs/embedding-c.md` with
   the HELLO and a raw Wolfram `ForeignFunctionLoad` example (as `bindings/wolfram` opens with).
3. **Release artifacts** (D9): needs the maintainer's approval (`.github/`).

## 4. Consequences

- mutsu becomes usable from C and from any FFI (Wolfram, Python `ctypes`, Julia `ccall`,
  Node `ffi`) without Rust in the host's toolchain. #20336 can be served by a Wolfram
  package written outside this repository.
- The ABI is a second stable surface beside `mutsu::embed`. Because it wraps only `embed`, the
  evaluator's internals (including any later crate split) stay free to move. A change the ABI cannot express
  additively bumps `MUTSU_ABI_VERSION`.
- Copying values out costs O(size of the result) per call. This is the same as `embed`, and
  acceptable for a scripting boundary.
- The library carries the whole interpreter. Its size is that of the `mutsu` binary minus the
  CLI.

## 5. Alternatives and what is out of scope

- **Expose `Value` handles across the ABI** (raku++'s `RkValue` plus `rk_root`). This would give
  method calls on live objects, at the cost of a GC-rooting contract and a much larger header
  that pins the runtime's value model. Rejected for now. If a host needs live objects, a later
  ADR can add opaque object handles on top of `embed`.
- **Generate the header with cbindgen.** Rejected (D2).
- **Put the `extern "C"` functions in the `mutsu` crate itself.** That would make the
  library's `crate-type` carry `cdylib` for every Rust dependent and mix two stable surfaces in
  one crate. A thin crate keeps both clean (ADR-20842).
- **Host functions callable from Raku** (`rk_register`). These are useful for an embedder, but
  need a callback path into the runtime that `embed` does not have. Left for a later ADR.
- **A sandbox switch** (`rakupp --sandbox`). mutsu has no sandbox mode to expose. Out of scope.

## 6. Open questions

- Whether `mutsu_eval` of a program that calls `exit` returns `MUTSU_OK` with the value `Nil`
  (as `embed` ends the run) or a distinct status. The proposal is `MUTSU_OK`, with
  `mutsu_last_exit_code` available.
- The library's file name on Windows (`mutsu.dll` against the CLI's `mutsu.exe`). This is
  decided in the release slice.
