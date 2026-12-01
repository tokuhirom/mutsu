# The loop kernel's `Str` push runs without a call frame of its own

After the short-literal change, `for ^n { $s ~= 'x' }` still spent ~140
instructions per iteration, ~110 of them in the append helper. The helper
called `kernel_str_push`, which called the out-of-line `append_nfc`, so every
append saved and restored registers twice to push one byte.

The steady-state case is now inlined straight into the helper's entry: a
unique flat buffer of the expected length. Every other shape moves to a cold
out-of-line path. The push goes through the new `append_direct`, which is the
`Direct` arm of the shared `append_nfc` primitive (ADR-0117) and is always
inlined. The kernel calls it without building a `StrAppendPlan`. The
uniqueness probe (`str_body_mut`) now checks the word's tag with one masked
compare, where it used to run the general `classify`, and every in-place `~=`
goes through that probe.

The loop now costs ~95 instructions per iteration, down from ~142 (callgrind,
150k/300k iterations). On a 4-core container, with release builds of the same
tree, the fastest local `string-concat@section` run dropped from ~1.85 ms to
~1.51 ms, against rakupp v5.9.0's ~1.0 ms (#19681).
