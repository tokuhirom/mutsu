# Frame-lexical routines run their TRIR chunk

A `my sub` that its declaring routine only ever calls by bare name is a
frame-lexical routine (ADR-0113): it is in no registry, and its call goes
straight to the routine. That call never tried TRIR, so such a routine ran its
untyped body even when it had a chunk. Every helper of JSON::Fast's `to-json`
is such a routine, so the TRIR work of ADR-20992 could not reach the encoder
(#20992).

The frame-lexical call now enters the chunk under the same admissions as the
by-name door. The routine's free variables are its declaring activation's,
so a frame entered this way seeds them from the hidden aliases the declaration
bound (mutsu#9111). It does not use the per-chunk cache or a mainline bucket,
because a program-scope routine of the same name and body can share the
chunk, and its bindings are not this activation's. A reseed after a call
re-reads the activation's cells from the frame's own region.

A TRIR body that calls a sibling frame-lexical routine reaches the sibling.
Before, its `CallGen` dispatched by name, and the registry does not hold the
sibling. The declaring routine's frame-lexical pass now gives the body's chunk
the same call table its bytecode gets. A sibling with a chunk runs linked, and
one without a chunk runs untyped.

`t/vm/scope/adr20992-trir-frame-lexical-call.t` pins TRIR on, TRIR off and
rakudo's transcript, and checks that the routines are entered. Found on the way
and filed: #21045 (a TRIR call to a nested sub named like a builtin calls the
builtin).
