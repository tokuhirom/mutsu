# Calls of small methods from a specialized method cost less

A method that the specializing tier compiled used to prepare a full call for
every method it called, however small. It now runs a callee that only computes
a value from its receiver and arguments, or only stores into its receiver,
directly on its own operands (ADR-22989 N4, first slice).

A method whose own calls are all of that kind is also entered without a
prepared call, up to three levels deep. If such a run meets a call it has to
really make, it gives up before it has changed anything and is started again
as an ordinary call.
