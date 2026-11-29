# A method call on local variables borrows its operands instead of cloning them

`$p1.distance-to($p2)` used to read `$p1` and `$p2` onto the operand stack as clones and
drop both clones after the call: for an object, ~150 instructions and four atomic
read-modify-writes per operand, paid even when the answer came from a method kernel or a
generated accessor that never keeps the operand.

The receiver's `GetLocal` of such a call now asks the call site's inline cache first. When the
answer is a kernel or an accessor read, the operands are moved out of their slots, lent to the
lane as `&[Value]` and moved back: no reference count moves. A per-chunk memo marks the
`GetLocal`s that start such a call shape, so no opcode changed and no analysis or native
compiler had to learn a new one; the JIT lowers a marked read through a shim that either runs
the borrowed call or the read. Any other answer, a cell or a repeated variable leaves the
sequence exactly as it was.

The design, its soundness argument and the next two stages (a last-use move into a callee
frame, and one reference count per GC node instead of two) are in
[ADR-19599](../../docs/adr/19599-call-operands-are-borrowed-and-a-gc-node-has-one-count.md).
