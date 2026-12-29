# The `multi` candidates of a routine stay in the routine

A routine that declares `multi f` and calls another routine with a `multi f` of
its own made the call inside the second one ambiguous: both families were
visible while it ran (#25475). Each routine now dispatches over its own
candidates.

A `multi` declared two routines deep could also run the body of a candidate
with the same signature in an unrelated routine. It runs its own now.
