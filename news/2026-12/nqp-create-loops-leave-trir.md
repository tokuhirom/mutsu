# `nqp::create` loops run as loop kernels, not on TRIR

A routine whose `nqp::` loop runs `nqp::create(C)` of a class named by a
bareword is now left to the bytecode path, where a loop kernel takes the loop
(as a value slot for `$t = nqp::create(C)`, or as a scalar-replaced object for
`$t := nqp::create(C)`). TRIR, which took such routines before, spent about
1,000 instructions per iteration on its op loop, the class operand and the
create. The same rule already sent constant-key hash loops to the kernel.

The `nqp::create` row of the ADR-9291 bench went from 44 ns to 31 ns per
iteration (rakudo: 16.9 ns).
