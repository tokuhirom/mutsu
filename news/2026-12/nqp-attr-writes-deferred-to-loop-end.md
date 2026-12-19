# Loop kernels store attribute writes once, at the end of the run

A loop kernel that writes object attributes (`nqp::bindattr_i`,
`nqp::bindattr_n`, or `nqp::bindattr` of a number) and does nothing in the
loop that could look at them (no call, no attribute read, no inlined method)
now keeps the written values in registers and stores each attribute once,
when the kernel's run ends. Before, every iteration took the object's write
lock and stored the value.

- **Same result.** Nothing that runs during the kernel can see the attribute,
  so the store at the end is the one the last iteration would have made.
- **Bails.** A bail stores the values of the last completed iteration, the
  same state the per-iteration commit left, and the interpreter reruns the
  bailed iteration from there (ADR-9291 Amendment 1, §A1.3).
- **Other threads.** Another thread that reads the attribute while the loop
  runs, without any synchronization, sees the value from before the loop
  until the run ends. Raku gives no ordering for such unsynchronized reads.

The ADR-9291 bench rows went from 44 to 0.6 ns per iteration for
`nqp::bindattr_i` and from 45 to 0.6 ns for `nqp::bindattr` (rakudo: 8.9 and
32.4 ns).
