# The light closure call takes `|slip` arguments

A code value called with a `|slip` argument, such as `bench-ripemd-rounds`'
round functions `(BEGIN [...])[$j div 16](|$A[1..3])`, always declined the
light closure entry and ran through the general value call (#19693).

The light door now spreads the slip itself, exactly as the general call does
(`append_slip_item` per item), into a fresh argument list. The stack is left
untouched until the call is admitted. A spread item that is a Pair declines,
so a named argument hidden in a slip still takes the general path. The spread
(`spread_slip_args`) reads the call site's descriptor in place and allocates
only the result. The general path's copy of the stack plus a position vector
had cost about 2.3k instructions per call.

The 3,200 round-function calls per `bench-ripemd-rounds` run now run light:
241.9M instructions instead of 251.9M (-4.0%), 257.1M instead of 267.1M with
the JIT, and 13.7% fewer allocations.

#19790 then made a slipped slice carry its elements' cells, so that an
`is rw` parameter could bind them (#19780). That took the lambda and the
round functions off the light path again: ripemd measured 336.2M on main.
The light shape now admits the non-vivifying cell producer
(`IndexInvocantRef`). The light value door takes the values out of the spread
cells when every parameter binds readonly, and declines when a parameter
binds as passed. Against that main, ripemd is at 248.1M (-26.2%), and 262.4M
(-25.2%) with the JIT.

Found along the way: `$f(|@a[0,])` does not hand an `is rw` parameter the
element's container (#19780).
