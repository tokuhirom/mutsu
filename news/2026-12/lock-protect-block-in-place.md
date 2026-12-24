# The block of `$lock.protect: { ... }` runs in place

`$lock.protect: { $x++ }` built a closure for every call, never read what it had captured, and copied
the enclosing variables in and out by name. The compiler now puts the block's code where the call
stands, as it does for `do { ... }`, and a new opcode runs it between taking the lock and giving it
back (ADR-15530). It does so where only the block's value is used: a statement, the right side of an
assignment to a scalar, the end of a routine, a `return`. A receiver that is no plain `Lock` or `Lock::Async` (a
subclass, a wrapped `protect`, a user class with a method of that name) still gets the ordinary call.

Every other `.protect` now calls the block as the closure it is. The path that ran it inside the
caller's frame is gone, and with it the name-by-name copying. So the block is a block everywhere:
`state` in it starts over with each evaluation, `temp` is restored at its end, and a matched `when`
ends the block and not the `given` around the call (#23763). A lock is given back even when a Rust
panic unwinds through the block.
