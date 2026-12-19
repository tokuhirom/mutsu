# Loop kernels write `nqp::bindattr_i` / `nqp::bindattr_n`

A loop that writes a native attribute of an object it holds, with
`nqp::bindattr_i` or `nqp::bindattr_n`, now stays in a loop kernel. Counters
and accumulators kept in attributes, as nqp-heavy modules (the `::Fast`
family) keep them, no longer take the loop off the kernel.

- **Buffered, then committed.** A write does not happen when its op runs. The
  kernel keeps the value and writes it at the end of the iteration, after the
  iteration's last bail point. A bail anywhere in the iteration therefore
  reruns it on the interpreter from the state the kernel saw, and each write
  happens once (ADR-9291 Amendment 1, §A1.3).
- **What the kernel declines.** A read of an attribute after its write in the
  same iteration, a second write of the same attribute, and a written object
  that another variable of the loop also holds. Those loops keep running on
  the interpreter.
- **`nqp::decont($obj)`** around the object, which rakudo needs for an object
  in a `Scalar`, is now taken for attribute reads and writes.

Per iteration (callgrind, release build), `nqp::bindattr_i` went from 2,177 to
506 instructions. This is stage K2 of ADR-9291 Amendment 1. Its gate (50 over
the empty loop) is not met: the rest is the store's own lock and guard checks.
