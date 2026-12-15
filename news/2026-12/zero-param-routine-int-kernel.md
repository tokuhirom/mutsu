# A parameterless routine can run as a native int kernel

`sub answer() { 42 }` never ran as an ADR-19288 native int kernel. Admission
asked for one to six parameters, and a parenthesized zero-argument call
`answer()` carries the parser's callsite-line marker as its only argument,
which no kernel takes. Admission now also accepts an empty signature, and the
call site sets the marker aside for the kernel, putting it back if the kernel
declines. A `$t = answer()` loop costs 2,618 instead of 3,466 instructions per
iteration (callgrind, release build). A routine whose kernel compile was
declined skips the marker handling, so other zero-argument calls cost the same
as before.
