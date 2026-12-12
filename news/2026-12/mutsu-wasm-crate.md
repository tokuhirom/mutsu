# The browser build moves to its own crate

The `wasm_bindgen` entry points (`evaluate` and the `Repl` class the site and the
`@tokuhirom/mutsu` npm package call) left `src/lib.rs` for a new thin crate,
`crates/mutsu-wasm`, which also takes the `cdylib` crate type: the interpreter library is now a
plain `rlib` (ADR-20842's second slice, #20842).

The session logic the REPL class needed moved into the library as
`mutsu::repl_session::ReplSession` — one interpreter kept alive across lines, the
bracket-continuation buffer, and collecting a whole program's output — so the wasm crate only
turns its results into JSON strings, and a future C-ABI binding can drive the same session.
`scripts/build-npm-package.sh` builds the new crate under the old output name, so the published
files (`mutsu.js`, `mutsu_bg.wasm`) keep their names.
