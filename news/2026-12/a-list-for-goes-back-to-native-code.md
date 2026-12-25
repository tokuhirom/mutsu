# A `for` over a list goes back to native code after a rare branch

A `for @a -> $x { ... }` that left its native loop for a rare branch stayed on the slow path until it ended. It now runs that one iteration there and goes back, as `while`, `loop` and `for` over a range already did (#23969).
