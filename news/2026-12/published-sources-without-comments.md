# The published `mutsu` crate ships without `//` comments

The archive of the `mutsu` crate was about to pass the 9 MiB `make check-package-size` allows,
and a quarter of it was comments. `scripts/publish-crates.sh` and `check-package-size.sh` now
package a copy that `scripts/stage-packages.py` writes, in which the plain `//` comments of
`src/` are gone: 8.85 MiB becomes 6.60 MiB. The repository keeps every comment, docs.rs still gets
the doc comments, and each stripped comment leaves its line behind, so line numbers in a panic or
a backtrace match the repository.
