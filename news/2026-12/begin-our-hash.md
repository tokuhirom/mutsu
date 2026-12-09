# A BEGIN reaches an `our %h` at parse time

The unit pad now holds the program's top-level `our %h` too, as it already held
`our $x` and `our @a` (ADR-20414 B1, #20166): `our %h; BEGIN { %h<a> = 1 }`
runs at parse time, and the unit's declaration adopts the hash and publishes it
in `GLOBAL`. It waited on #20485, a hash element store by a routine the `BEGIN`
calls, which went to a copy of the hash. Reaching the hash as `%GLOBAL::h` still
keeps the `BEGIN` in the prologue.
