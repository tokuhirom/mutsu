# CArray element stores run NativeCall's method body without a frame

`$carray[$i] = $value` runs NativeCall's `ASSIGN-POS`, whose body is a few
`nqp::` ops (`nqp::bindpos(self, nqp::unbox_i($pos), nqp::decont(value))`).
mutsu already ran such a body in its straight-line method lane, but still
pushed a locals frame, switched units and ran the op loop with its polls, and
every `nqp::decont` / `nqp::unbox_i` / `nqp::unbox_n` went through the
generic op path (argument vector, `Proxy` normalization, name-keyed table
walk).

A straight-line body made only of local reads, `nqp::` ops and container
derefs now runs without the frame: each local read pushes the value the lane
would have stored in that local, and each op runs as its opcode does. And
`nqp::decont`, plus `nqp::unbox_i` on an `Int` and `nqp::unbox_n` on a `Num`,
answer directly; any other operand keeps the generic path, its coercion and
its errors.

Measured with callgrind (#21074): a `CArray[Str]` store in a loop went from
26,700 to 23,800 instructions per iteration.
