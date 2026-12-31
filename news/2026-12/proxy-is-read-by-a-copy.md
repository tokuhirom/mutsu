# A `Proxy` is read by what keeps a value of its own

`is copy` parameters of blocks, methods, `for`, `.map` and `.grep`, and named
ones, wrote through a `Proxy` they were given; they now copy what it reads.
`temp` and `let` of an element, a hash entry or an `is rw` method that holds a
`Proxy` restore the value it had. A read-only parameter reads the `Proxy` once,
when it is bound, and an `Int :$x` accepts one. A slurpy array can be written
after it took a `Proxy`, and `($a, p()) = (p(), $a)` swaps the two values.

An error of the `FETCH` leaves a call with a `*@a` parameter now, and a `FETCH` that answers a junction threads the call.
