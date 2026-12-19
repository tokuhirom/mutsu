# `nqp::atkey` / `existskey` / `bindkey` on a plain hash skip the generic nqp dispatch

Outside a loop kernel, each `nqp::atkey($h, 'k')`, `nqp::existskey` and
`nqp::bindkey` call went through the generic nqp op table: name lookup,
operand conversion and the `AT-KEY` method fallback, about 1,900
instructions per call on top of the surrounding code (ADR-9291 N4).

`exec_nqp_op` now answers these three ops directly when the target is a
plain `Hash` (or a container holding one) and the key is a `Str`; anything
else (a Proxy, a VarRef, a non-hash target) still takes the generic path.
The direct path and the nqp op table share one implementation of each key
operation (`runtime/nqp_hash_key.rs`).

With loop kernels off, a loop doing one `nqp::atkey` per iteration went
from about 2,780 to 2,065 instructions per iteration (a plain assignment
loop is 870); `bindkey` from 2,740 to 1,980. The ADR's 300-instruction
gate for N4 is not met yet: the rest is the nqp op's own frame of argument
evaluation, and loops that kernels accept already skip it (K4).
