# Stringifying a `Str` value copies its body directly

`Value::to_string_value` -- the owned-`String` form of a value, taken for hash
keys, joins, interpolation and many builtins -- turned a `Str` into a
`String` with `to_string()`. On the body type that is the blanket `ToString`
through `Display`, so every call ran the formatter (`Formatter::pad`) into a
buffer that grows as it is written. It now copies the body's text in one
exact-size allocation.

Callgrind, `BENCH_DET=1`, against `main` at 6d3d3284: `bench-string`
157,763,698 -> 156,360,708 instructions (-0.9%), `bench-json-fast-encode`
532,518,627 -> 528,746,002 (-0.7%), `bench-hash` unchanged.

Found while ranking `bench-json-fast-encode`'s allocation sites: its single
`nqp::join` per encode copied ~470 output pieces this way first; B3's
`nqp::join` change (`perf/nqp-join-no-piece-copies`) removes those copies
altogether.
