# A BEGIN-time capture of a package body's scalar keeps its own container

A package or class body's run gives its own `my` scalars fresh containers, as
rakudo's pad clone does. A container a `BEGIN` captured at compile time
therefore does not see the body's later assignments:
`package P { my $p = 1; our @l; BEGIN { @l = [\($p)] }; $p = 3 }` leaves
`@P::l[0][0]` as `(Any)`.

mutsu used to treat such a scalar as a unit-mainline one. ADR-19885 makes a
mainline declaration adopt the container a BEGIN captured, so the capture
followed the body's run and read `3`. Captures of a package body's own slots
are now excluded from that adoption, and get a cell of their own holding the
value at BEGIN time (#20022).

A value-form `BEGIN` in a package body (`our @l = BEGIN { ... }`) still runs
at run time, so it sees the run-time container. Lifting it is the rest of
#20022.
