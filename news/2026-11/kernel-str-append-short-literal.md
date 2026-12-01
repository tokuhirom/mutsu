# A loop kernel's short Str literal travels in the helper's immediate

ADR-19681 let a loop kernel carry an append-only `Str` slot, which took
`for ^n { $s ~= 'x' }` from ~1,090 to ~253 instructions per iteration. About
200 of the instructions left were in the append helper. It viewed the literal
out of the constant pool, viewed the slot's `Str` again to check its length,
and pushed one byte through `memcpy`.

A literal of up to 7 bytes now reaches the helper packed in the call's
immediate. The helper pushes it after a single payload probe of a unique flat
buffer of the expected length (`Value::try_push_direct_in_place_at`). A shared
buffer, a strand list or a slice still takes the previous path. The shared
`append_nfc` primitive's `Direct` arm is now inlined and pushes a one-byte
suffix without calling `memcpy`. Every in-place `~=` uses that primitive, so
all of them benefit.

The loop costs ~138 instructions per iteration (callgrind, 150k/300k
iterations). The local `string-concat@section` median dropped from 3.47 ms to
2.18 ms on the same profiling build (#19681).
