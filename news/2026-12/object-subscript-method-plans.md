# Subscripts on objects with their own AT-POS are faster

`$obj[$i]` and `$obj{$k}` on an instance of a class with its own `AT-POS` or
`AT-KEY`, stores through `ASSIGN-POS` and `ASSIGN-KEY`, and `$obj(...)` through
`CALL-ME` now reuse the resolved method the way `$obj.method` does, instead of
finding it by name each time.

A multi method whose candidates differ by `where` clauses, called through its
method object (`$obj.$method($x)`), ran the candidate chosen for the first
argument again for later arguments of the same type. It now picks the
candidate for each call.

A parameter typed `Callable` or `Code` no longer sends the call through the
general binder when it is given a routine or a block.

A use of an infix operator the program introduces (`sub infix:<foo>`, `1 foo 2`)
is compiled as the call of its routine and runs as fast as one.

A sub that returns a `Proxy` whose `FETCH` answers another container or `Proxy`
now returns the value at the end of that chain.
