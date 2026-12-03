# A call argument owes its parameter's Scalar instead of allocating it

Since #17094, a routine that returns one of its plain parameters bare hands
out a fresh read-only Scalar. With the JIT off, `bench-tak` paid 17% for it:
`tak(tak(...), tak(...), tak(...))` made one cell per inner call, only for the
outer call to bind the value out of it again.

ADR-20111 Option S settles that debt on the operand stack. A call whose result
is directly a positional argument of an enclosing call, or the operand of a
`return f(...)`, is marked at compile time. When the callee returns a
parameter bare under such a site, the light call path records the stack
position as owing the Scalar in a per-frame bitset (`OwedArgs`, two words
beside the frame's slot window). The enclosing call is the position's only
consumer. Its `exec_call_func_site` entry pays the Scalars by default, and
keeps the values bare only when the light-call cache reaches a routine whose
parameters at the owed positions bind by value (a plain `$` parameter). A
`Return` hands an owed value on to its own caller's site, pays it, or gives it
to a value-only caller. A parked `await` or a suspended `gather` pays every
owed position before the stack is saved. A raw, sigilless, `is raw` or `is rw`
parameter, a multi, a wrapper, a builtin and a slip all still see the Scalar,
and a Pair result is paid at once.

`callgrind`, net instructions, against 649f5eb3a6 (the commit before #17094's
cost), with the merge base of this change for comparison:

| benchmark | merge base | this change |
| --- | --- | --- |
| `bench-tak` | +17.1% | +4.4% |
| `bench-tak+jit` | +1.29% | +1.23% |
| `bench-fib` | +0.62% | +1.7% |
| `bench-fib+jit` | +0.04% | +0.03% |

#20099 stays open: its ±1% close condition is not met for `bench-tak` or
`bench-fib` with the JIT off.
