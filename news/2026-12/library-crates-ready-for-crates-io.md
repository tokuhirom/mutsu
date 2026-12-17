# The library crates are ready for crates.io

The four crates the library is made of, `mutsu-syntax`, `mutsu-core`, `mutsu-compiler` and
`mutsu`, can now be published to crates.io (ADR-22524 slice 5, D8). Nothing is published yet:
that happens only when the maintainer asks for it in a release.

- Each crate's `include` list ships only its sources and its license. `mutsu` also ships the
  data it compiles in: the built-in `Rakudo-Core` modules and the vendored `RakuAST::Deparse`.
  `t/`, `roast/`, docs and benchmarks stay out. `cargo package` builds all four from their
  packaged sources.
- The crates depend on each other with an exact requirement (`=1.0.0`): the lower three are
  implementation details of `mutsu` and change without semver care. The release bump moves the
  pins with the workspace version.
- `make check-package-size`, also a CI step, packages the four crates (no build, about 5 s) and
  fails when an archive passes 9 MiB, a MiB below crates.io's limit, or when a pin does not match
  the workspace version. Today: `mutsu-syntax` 3.0 MiB, `mutsu-core` 1.5 MiB, `mutsu-compiler`
  0.8 MiB, `mutsu` 8.6 MiB.
- `scripts/publish-crates.sh` publishes them in dependency order from the release tag
  (`--dry-run` packages and builds them without uploading). The `cut-release` skill has the
  steps. The first publication is manual, because crates.io's trusted publishing needs the crates
  to exist first.

Built-in core modules have no file to key a precompilation entry by, so an embedder compiles
them on each load; on-disk modules are cached when the embedder turns on `precompile_modules`.
