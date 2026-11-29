# A declared hash or array answers type checks from the memo

The type-check memo keys a plain `Hash`, `Array` or `List` by its built-in
type, but it refused any container carrying a descriptor name. A `my %doc`
declaration stamps one (`"%doc"`, what `.VAR.name` reports), so every
`nqp::istype` on a declared container took the full check, ~19k instructions
each. No type check reads that name, so a named container now keys like an
unnamed one.

JSON::Fast's `to-json(%doc)` hands the declared hash itself to `jsonify`, whose
type chain asks thirteen checks of it per call: on
`bench-json-fast-encode` that removed the last 780 uncached checks,
564.2M → 549.3M instructions on the JIT row (−2.6%).
