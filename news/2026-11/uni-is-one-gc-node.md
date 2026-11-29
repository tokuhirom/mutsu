# A Uni is one GC node with its codepoints inline

A `Uni` value used to be an `Arc<UniData>` whose codepoint store sat in a
second, separately allocated `Gc<UniCodes>` node. Building one therefore cost
two node allocations before its buffer, and dropping one cost two frees.
JSON::Fast's `parse-string-slow` builds two Unis per escaped string (the NFD
codepoints of the source and the output it decodes into), so on
`bench-json-fast-decode` these nodes made up about 15% of all allocations.

`Kind::Uni` now carries a `Gc<UniData>` that holds the `UniCodes` store
inline. Clones of a Uni value still share one store, the way two references to
a VMArray do, and in-place edits (`push_i`, `shift_i`, `splice`) go through the
node. The `Uni` method handlers borrow the payload instead of cloning it.

`Value::to_string_value` also copies a `Str` with `as_str().to_owned()`
instead of `ToString`, which went through `Display` and the formatter's
padding. That path runs for every `nqp::bindkey` key.

On `bench-json-fast-decode` (callgrind, `BENCH_DET=1`, the Uni change alone),
allocations went from 438,178 to 370,861 (-15.4%), and the instruction count
fell by 0.2-0.7% (run-to-run spread). The `to_string_value` copy removes about
250 instructions from each of its 15,000 calls in that benchmark. Refs #8673.
