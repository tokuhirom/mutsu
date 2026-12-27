# Integer loops written with `nqp::` ops run as machine code

A small routine whose loop is `nqp::while(nqp::islt_i($i, $n), ...)` over native integers runs in
the typed op loop (TRIR), at some 20 machine instructions per op. The same loop in the main program
became a native loop kernel, at about one instruction per op, but a routine never got there.

Such a routine now counts its iterations while it runs in TRIR. Once its loops have proved long, about
4,000 iterations with an average above 96 per call, its next call runs as bytecode, where the loop
kernel takes over. A routine with short loops stays in TRIR, whose calls are cheaper. A routine that no
kernel accepts returns to TRIR for good. The switch happens between calls, so one single long call
still runs in TRIR to its end.

Nested integer ops such as `nqp::add_i(nqp::bitand_i($i, 1), $n)` are now known to give a native
integer, so they compile to the typed ops that the kernel understands.

| | before | now | rakudo 2026.12 |
|---|---|---|---|
| counting the odd numbers of 400,000 | 7.5 ms | 0.9 ms | 1.9 ms |
| timed section of `bench-nqp-hot-paths` | 10.0 ms | 1.4 ms | 3.5 ms |

Memory: a compiled TRIR routine is 4 bytes larger, for the counter. A routine that switches also keeps
its kernel's machine code, as every other loop kernel does. The benchmark allocates 20,003 blocks
instead of 23,340.
