# A call whose result an operator reads skips the parameter's Scalar

Since #17094, a routine that returns one of its plain parameters bare hands
out a fresh read-only Scalar. With the JIT off, that cost `fib` 15%. A call
whose result is only an operand of `+ - *` or a numeric comparison
(`fib($n - 1) + fib($n - 2)`) is now marked at compile time. The callee's
`ReadonlyParamCell` then hands the value out bare, because the operator would
only read through the Scalar. Every other use still gets the Scalar: `.VAR`, a
`:=` binding, an argument to a raw parameter, or the operand of a user infix
that may take it `is raw`.

A plain `$` parameter now binds a read-only cell argument's value, as rakudo
binds a fresh container. The common `GetLocal` + `ReadonlyParamCell` pair is
one op, `ReadonlyParamLocal` (#20099).
