# An `nqp::istype` site answers a hit without a lock or a line sync

An `NqpIsTypeC` site (`nqp::istype(EXPR, Type)` with a constant type, the
shape JSON::Fast's `jsonify` dispatcher runs up to fifteen times per value)
kept its four cached answers behind a `Mutex`, and every execution first
synced the current source line. A hit now reads the ways as a seqlock built
from atomics only (no `unsafe`): the reader keeps an answer only when the
sequence counter was even and unchanged across its loads, and a writer that
finds another write in flight skips its store, since the cache is only a copy
of the type-check memo. A hit runs nothing that can report, so it also skips
the line sync; a miss syncs before taking the general path, as before.

`bench-json-fast-encode` (profiling build, JIT on, `BENCH_DET=1`, warm, whole
process), on top of the raw-bind fix: 313,928,287 → 308,397,357 Ir (−1.76%).
