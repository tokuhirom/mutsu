# Loop kernels carry append-only `Str` slots

`for ^n { $s ~= 'x' }` used to stay on the interpreter: ADR-19288's loop kernels carried only
`Int` and `Num` slots, so every iteration paid the loop driver, a re-entry into the JIT body and
the fused `~=` opcode's gates — about 1,090 instructions for a one-byte append, and
`string-concat@section+jit` sat at 10.4x Raku++ (#19681).

A loop kernel now carries a local `Str` slot that the body only appends literals to (`$s ~= 'x'`
and `$s = $s ~ 'x'`; Proposed ADR-19681). The string stays in its slot and is grown in place
through the same append primitive the opcode uses; the kernel's machine word for it is the
buffer's byte length. The opcode's per-append gates are asked once at kernel entry, through one
function shared with the opcode. A bail truncates the bailed iteration's appends off before the
generic rerun, which is exact because only literals whose join cannot compose are admitted.

The loop drops to ~253 instructions per iteration, and the local `string-concat@section` median
went from 8.75 ms to 3.02 ms (rakupp: 0.78 ms).
