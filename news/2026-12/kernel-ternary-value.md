# A recursive sub whose body is a `?? !!` expression runs as a native kernel

`sub fib($n) { $n < 2 ?? $n !! fib($n - 1) + fib($n - 2) }` was never
compiled to a native int kernel (ADR-19288): kernel admission only accepted
statement-level control flow, with nothing on the stack where two branches
meet, so a body whose value is a conditional expression was declined and
every call went through the general call path. A join may now carry machine
integers on its edges, which become the joined block's parameters, and a jump
may target the end of the body. A routine that also returns a parameter's
read-only Scalar still declines.

Raku++'s `fib` kernel (`fib(29)`): 374 ms to 20 ms.
