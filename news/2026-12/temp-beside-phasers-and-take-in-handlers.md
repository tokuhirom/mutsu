# `temp` beside phasers, and `take` in a `CATCH` or a `LEAVE`

- A block with a `LEAVE`, `ENTER`, `KEEP`, `UNDO`, `PRE` or `POST` never took back its `temp`, nor a `let` that failed: `{ LEAVE say 1; temp $x = 9 }; say $x` printed 9.
- The phasers of a block's exit see what a `temp` gave back, in a routine, a closure and a loop as well.
- A lazy gather no longer starts its body again after a `take` in a `CATCH`, a `CONTROL` or a `LEAVE`: `lazy gather { CATCH { default { take 7; take 8 } }; take 1; die }` gave 1 7 1 7 without end.
- A `let` in a `gather` that ends in a loop is undone, and the last value of such a body is no longer reported as useless.
