# Loops in a nested `my sub` that read the outer routine's variables run natively

A `my sub` nested in a routine reads the routine's lexicals as free variables
(`GetLexFree`). A hot loop over such a read, like a scanner's
`$probe++ while $probe < $len` where `$len` belongs to the enclosing routine,
could not run on the native loop kernel, so every iteration was stepped
through the interpreter (#17971).

The loop kernel now reads such a scalar through a helper on every iteration,
as it already does for a closure's captured variable. The read still goes
through the variable's cell, so a write from another thread is seen as
before. The checks that decide whether the slot may answer are made once at
loop entry, because they only change when code runs and a kernel runs none.
When the loop is the call's first reader, entry fills the slot first, just
as the first read would.

Measured on a release build (callgrind instructions): the issue's loop costs
155 instructions per iteration, down from 988. The same loop over a local
copy of the variable costs 18.
