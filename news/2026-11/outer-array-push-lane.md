# Pushing onto an outer array from a sub is an in-place append

`@a.push($v)` on a local `@a` compiles to `ArrayPush` and takes the lean
local push. On any other `@a` -- a routine-nested sub's free variable, a unit
lexical read from a top-level sub -- it compiles to `CallMethodMut`, which ran
the whole generic mutator dispatch: about 18-21k instructions per push against
3.6k for a local.

The push itself is an append to the receiver's node, which every holder
shares, and the element semantics (declared type, native backing,
`is default`, shape) live on that node, which is why a push through an `@x`
parameter checks them there. So when the receiver the read left on the stack
is an ordinary `Array` with none of those, the pushed value is a plain
immutable scalar and no other thread can mutate the node, `CallMethodMut` now
appends in place and returns, as the lean local push does. Every other push
takes the generic path unchanged.
