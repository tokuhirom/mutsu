# A Hash or Array value's type checks are remembered like a scalar's

JSON::Fast's `jsonify` decides what to write with a chain of about fourteen `nqp::istype` checks per value: `Bool`, `IntStr`, `RatStr`, `NumStr`, `Enumeration`, `Str`, `Int`, ..., `Associative`, `Positional`. The type-check memo (`type_accepts_memo.rs`) answered these from one hash probe for a plain scalar or an instance. A Hash or Array value fell through to the full type-matching walk instead, on every check, at about 19,000 instructions each.

The memo now also takes a plain `List`, `Array` or `Hash` value. Its class and roles are fixed by its built-in type, and what it holds plays no part in a nominal check. An itemized container (a Hash or Array held in another container's element, which is most of what `jsonify` sees) keys apart from a bare one, since it is also a `Scalar`. Anything that carries a type of its own keeps the full check:

- a typed, defaulted or declared container (`my Int @a`, a `Map`);
- an object hash;
- a shaped, lazy or native array, or an nqp typed list;
- a bound slice or row view.

Callgrind, profiling build, `bench-json-fast-encode` (BENCH_DET):

| | before | after |
| --- | ---: | ---: |
| instructions | 650.2M | 571.3M (-12.1%) |
| `nqp::istype` (inclusive) | 105.4M | 28.4M |
| allocations | 244,242 | 238,052 |
