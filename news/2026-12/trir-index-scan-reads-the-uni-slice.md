# A TRIR index scan over a `Uni` reads its codepoint slice directly

JSON::Fast's `str-escape` walks the `.NFD` of every string it escapes with an
index loop that TRIR fuses into one `IndexScanRun` op. That op still paid a
call to the generic `nqp::atpos_i` and a fresh element count for every
codepoint it stepped over. When the scanned list is a `Uni`, nothing the scan
runs can change it, so the op now takes the codepoint slice once and walks it,
making the same stores into the index and code slots in the same order; any
other list, and a negative start index, keep the general loop.

`bench-json-fast-encode` with the JIT on (profiling build, `BENCH_DET=1`,
warm, whole process): 361.9M to 351.5M instructions, -2.9%. The whole
difference is `atpos_i` (5.75M, gone) and the scan's own loop (#8673).
