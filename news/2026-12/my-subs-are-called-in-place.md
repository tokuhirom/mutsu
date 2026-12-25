# A `my sub` is called in place

A call of a `my sub` with plain positional arguments moved them into a list
and back on every call. It now runs the routine on the operand stack, as a
call of a top-level sub does: `f('a')` in a loop takes 2,880 instructions
instead of 4,400, also from one `my sub` to its sibling. Named, slipped,
`Pair`, junction and `Proxy` arguments take the way they took before (#17971).
