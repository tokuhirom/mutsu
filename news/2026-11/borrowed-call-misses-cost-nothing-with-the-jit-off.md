# A borrowed method call's misses no longer slow the interpreter down

Stage 1 of ADR-19599 (#19620) lets a method call on local variables lend its
operands to a method kernel or a generated accessor instead of cloning them.
With the JIT off it cost +1.6-1.7% instructions on `method-call` and
`bench-class`, although with the JIT off only accessor reads can borrow.

Three things made up that cost, and each is gone:

- the stack-based kernel lane lent the operand stack out before it checked
  that the site's plan had a kernel that could run, and the accessor lane
  lent out the whole stack to read one receiver. The kernel lane now refuses
  first, and the accessor lane moves only the receiver off the stack;
- every interpreted `GetLocal` that read an object called into the borrowed
  call to binary-search the chunk's call shapes. A per-chunk bit set now
  answers "does a shape start here" inline;
- a site whose cached answer cannot borrow (an unplanned call, a plan with no
  kernel, kernels off) probed the site cache twice per call. The shape now
  remembers, per receiver class and method generation, that the site declined,
  and skips the probe.

The site cache's wrap check also stopped resolving the method name to text
while no method is wrapped at all.

callgrind, `BENCH_DET=1`, second run, against `main` before #19620:
`method-call` -1.1% and `bench-class` -0.6% with the JIT off, where #19620
alone was +2.4% / +2.0%; with the JIT on, -4.1% / -2.9%, the same as #19620
alone.
