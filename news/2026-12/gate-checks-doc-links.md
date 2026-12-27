# The local gate checks doc links

`scripts/dev gate` has a `rustdoc` stage in its default quick profile. CI runs rustdoc on `main` only,
so a doc link to an item that had moved was found after its merge, by a red scheduled run. The gate
now names it before the pull request exists.
