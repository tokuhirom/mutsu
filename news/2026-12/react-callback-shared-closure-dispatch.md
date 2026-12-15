# More VM calls use shared compiled dispatch

`whenever` bodies and their phasers compile at the statement that defines them.
React now sends those callbacks through the shared VM closure entry.
Callable subscripts reuse the routine compilation cache when the callable has
no existing bytecode, and infix protos can run their declaration's compiled body.

Hyper calls and Array subclass storage calls use the compiled mutating resolver.
Custom HOW calls and declared caret methods use compiled method dispatch while
preserving the HOW invocant and the original type argument (#20195).

A chained assignment into a sequence uses the sequence's existing element
store. Writable element cells keep their identity, and assigning to a bare
element raises the read-only error for that element.
