# The library builds with no features again

ADR-20842 made the library's default features empty so that an embedder gets the interpreter
without the binary's choices, but that configuration did not compile at all on Unix (#21131):
`libc` was an optional dependency switched on by `native`, while the code calling it was gated on
`cfg(unix)`, a target. Nothing built the library on its own, so the 47 errors went unseen.

`libc` is now a plain dependency of every target except wasm32, the last `feature = "libc"` gates
became the matching target conditions, and the two helpers that only native code calls
(`NativeCallGuard`, `spawn_user_thread`) are gated with their callers. `make lint` and CI's
`lint-configs` job now clippy the library with no features, so the embedder's configuration stays
buildable.
