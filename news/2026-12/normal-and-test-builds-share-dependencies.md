# Normal and test builds share their dependencies

`cargo build` after `cargo test --no-run` recompiled `regex-syntax` and every
mutsu crate above it, because the tests' `regex` asked for more features than
the library's. Both now ask for the same set, so the second command takes 0.3 s
instead of three minutes. `scripts/check-build-features.sh` keeps it that way.
The dev profile writes line tables only: a cold build spends 28 s instead of
84 s in code generation. Build with `CARGO_PROFILE_DEV_DEBUG=full` to read local
variables in `gdb` (#23780).
