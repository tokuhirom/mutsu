# Typed NaN-box peeks replace `view()` on the hot single-variant probes

`Value::view()` decodes a word into a whole `ValueView` enum through the
out-of-line `view_kind` match, and most hot callers then asked it one yes/no
question: is this a container cell, an array, an instance, a string? On
`bench-json-fast-encode` one warm workload made about 1.15M `view_kind` calls
(13.8 instructions each, plus the caller's re-match of the returned enum).

New typed peeks answer one variant from the tag: `as_container_ref`,
`as_container_view`, `as_array`, `as_array_data`, `as_instance`,
`plain_instance_class`, `builtin_scalar_type`, `is_hash_view` and
`is_promise_value`. Each returns exactly the payload the matching `ValueView`
arm carries, for exactly the kinds `view_kind` maps to it (a unit test checks
this over every variant), and tests the tag with one masked compare. The
profile-named callers use them: nqp `atpos_i` and the list editors,
`deref_clone` / `with_deref`, TRIR's outer seeding, the `SinkPop` and
`SinkPopAssign` tails, the nqp REPR check, string concatenation and `join`,
the method-site caches and the light sigilless binder.

A `Str` word, the most-cloned heap kind (about 60% of all payload ops on that
benchmark), now bumps and releases its `Arc` in place in `Clone`/`Drop`
instead of going through `payload_op`'s jump table and an out-of-line
`arc_op`, and the nqp `istype` site moves its operand off the stack instead of
cloning it.

Measured with callgrind as the difference between three and one warm
workloads, so startup is excluded: `bench-json-fast-encode` went from 374.1M
to 348.0M instructions per workload (-7.0%), `bench-class` from 167.4M to
157.5M (-5.9%). `view_kind` calls fell by about two thirds and `payload_op`
instructions by about half.
