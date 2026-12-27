# Broken doc links are caught before the merge

The `lint-configs` job runs rustdoc with `-D warnings` on pull requests again. Since 2026-12-14 only
the scheduled run on `main` did, and 8 of its next 28 runs failed on that step, most of them on a
`` [`item`] `` link that no longer resolved. The step takes about 80 seconds.
