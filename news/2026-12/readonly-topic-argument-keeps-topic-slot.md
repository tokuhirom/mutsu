# A read-only topic passed as an argument keeps its given/with slot

ADR-19613 gives a `given`/`with` body its own `$_` slot when nothing in the
body can read `$_` by name. A body that passed a read-only topic as a bare
`$_` argument was refused that slot. The read-only mark lived on the env name
`_`, and only that mark kept an `is rw` parameter from binding the topic.
JSON::Fast's `jsonify` is that shape: `with obj { if nqp::istype($_, Bool)
... str-escape($_) ... }`. Every call therefore read `$_` by name for each
type test, and inserted and restored the env topic on every call.

The compiler now tracks the read-only topic's slot. A bare `$_` positional
argument of a named call compiles to the slot's own content. When the topic
aliases a container (a sigilless source bound to a variable, aliased on the
slot path as on the env path), that content is the container, so the callee
writes through it. Otherwise it is the value, which an `is rw` parameter
refuses and a sigilless one sees as a value. A read-only topic passed as a
named or method argument still keeps the env path.

On `bench-json-fast`'s timed workload this is 40.1M → 37.4M instructions
(-6.8%, callgrind, warm, release) toward #20135.
