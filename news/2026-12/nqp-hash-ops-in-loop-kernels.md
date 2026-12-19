# nqp hash ops run inside loop kernels

A loop whose body works an `nqp::hash()` storage with constant keys
(`nqp::bindkey`, `nqp::existskey`, `nqp::atkey`) now runs as a loop kernel
(ADR-9291 stage K4, Amendment 2). A `bindkey` is buffered and written at the
end of its iteration, after the iteration's last bail point, so a rerun on
the generic path never applies a write twice. A read after the write in the
same iteration compares its key with the buffered one and answers from the
buffer on a match. A key chosen between two constants
(`nqp::if(c, 'a', 'b')`) is a select of two key ids, and `nqp::add_i` /
`sub_i` / `mul_i` over a hash read wrap as the nqp ops do. A hash held under
a second name, a typed or object hash, and any other use of the hash's local
keep the loop on the generic path.

TRIR leaves a routine with such a loop (an `nqp::` loop doing a
constant-key hash op on a local) to the bytecode path, so that the kernel
gets it: TRIR runs those ops through the generic nqp op with boxed
operands, about 4.5x slower on that loop.
