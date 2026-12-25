# Calls of small methods from a specialized method cost less

A method that the specializing tier compiled used to prepare a full call for
every method it called, however small. It now runs a callee that only computes
a value from its receiver and arguments, or only stores into its receiver,
directly on its own operands (ADR-22989 N4, first slice).

A method whose own calls are all of that kind is also entered without a
prepared call, up to three levels deep. If such a run meets a call it has to
really make, it gives up before it has changed anything and is started again
as an ordinary call.

A call site in a compiled method also remembers the small callee it ran last,
and asks only whether the receiver's class, the argument types and the
declarations are still the same.

One call of such a method inside another, in nanoseconds for the outer call:
a method that adds two attributes 560 -> 345, one with an argument 570 -> 315,
a private one 504 -> 280, a setter 600 -> 475.
