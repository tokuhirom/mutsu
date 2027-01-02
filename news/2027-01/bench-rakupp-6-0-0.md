# Bench CI measures against Raku++ v6.0.0

The second reference of the bench CI, Raku++ (`rakupp`), moves from v5.12.0 to
v6.0.0 (released 2027-01-01). `RAKUPP_VERSION` in `bench.yml` moves the engine and
the kernels of the `rakupp-suite` series together, so that series also gets the
three grammar kernels (`grammar-raw`, `grammar-actions`, `grammar-lines`) that
Raku++ added after v5.12.0.

Since v5.13.0 the Raku++ downloads are built with a profile, and its release notes
report faster calls and number loops. A step in a `ratio vs rakupp` chart at the
version marker is therefore Raku++ getting faster, not mutsu getting slower.

Both rakupp caveats on bench-trend were checked again on the v6.0.0 binary: it is
still an ELF `EXEC` (non-PIE) executable, and it still answers
`JSON::Fast::from-json` with its own C++ parser.
