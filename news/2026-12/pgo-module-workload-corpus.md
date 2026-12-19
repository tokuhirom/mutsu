# PGO also trains on module-style workloads

The profile-guided release and bench builds trained only on a sample of `t/`, whose short tests
weight startup, parsing and compilation. `scripts/pgo-build.sh` now also runs the test suites of
eleven pinned ecosystem distributions (`scripts/pgo-workloads.txt`: Date::Calendars,
Config::TOML, XML::Class, Data::MessagePack, Format::Lisp and others) whose code is module-style:
classes with accessors, roles, named arguments, multis and grammars (ADR-22730 D1).

The tarballs are pinned by sha256 in `scripts/pgo-workloads.lock.json` and run in the ecosystem
sweep's bwrap sandbox. `make checks` verifies that none of them, nor any of their dependencies,
is loaded by a benchmark (`benchmarks/`, the rakupp suite or Anton's application benchmarks), so
the bench build is still not trained on what it measures. The corpus adds about 40 seconds of
training on four jobs.

On Anton's application benchmarks, none of which is in the corpus, the median wall time over
nine interleaved runs went from 47.6 s to 46.5 s in total (-2.4%), with Grid-graph -6% and
File-imports -5%.

`scripts/footprint.py` (ADR-22730 D2) measures the hot-code footprint, the number of 64-byte
lines holding 50/90/99% of executed instructions, on two workloads in `benchmarks/footprint/`.
