# A BEGIN-time read of a mainline scalar shares the container its declaration fills

ADR-19885 / #19885. In rakudo, the scalars of a compilation unit's mainline
live in its static lexpad. Their containers exist while the unit compiles, and
the mainline's only run fills those same containers. So a value built at
BEGIN time, or by a routine trait argument at registration, sees every later
run-time assignment to such a scalar. mutsu used to copy the scalar's value at
that point instead, and the copy stayed `Any`.

Now:

- `my $r := BEGIN { $x }` binds `$x`'s container. The lifted BEGIN's site
  reads the unit-level scalar itself, and the rewritten declaration is marked
  as a binding.
- A BEGIN-time capture (`BEGIN { [\($u)] }`) of a unit-mainline scalar that is
  still in its static state boxes the slot into a shared cell. The cell is
  recorded for the declaration to adopt, the path a hoisted sub's seeded cell
  already takes. `CompiledCode::unit_mainline` marks the unit's own mainline,
  an `EVAL`'d unit's included.
- A routine trait argument (`sub g() is probe(("x", $v))`) bubbles its
  container-capture edges, so the mainline's `my $v` boxes its cell at the
  declaration and the trait's list holds it.

A block's, routine's or loop's own scalar still gets a fresh container on
each run, as on rakudo. Precompiled units (#20021) and package and class
bodies (#20022) are not changed.

`t/control/begin-time-read-shares-mainline-container.t` pins the ADR's table
against rakudo.
