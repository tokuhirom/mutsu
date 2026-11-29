# `nqp::push_s` onto a native str array moves the value

JSON::Fast's encoder builds its output with `nqp::push_s(@out, ...)` onto a
`my str @out`, three or more times per value it writes. The VM's direct form of
the op popped both operands, dropped them, appended a clone of the value and
pushed another clone as the op's result.

For a `Str` pushed onto a native `str` array, every step of the general body
except the append itself is a no-op: the REPR check passes, the coercion is the
identity and the Buf/`Uni` probes miss. That case now moves the value off the
stack, appends it, and leaves it in the target's stack slot as the result. Any
other operand shape keeps the general path.

`bench-json-fast-encode`, callgrind, release build, second runs:

| | before | after |
|---|---:|---:|
| one warm workload | 317.0M | 305.7M (−3.6%) |
| `BENCH_DET=1` total | 380.1M | 369.4M (−2.8%) |
