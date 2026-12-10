# A role body runs at its class's parse-time compose

A role whose body holds statements (`role R { @log.push("body") }`) now
composes at parse time: its declaration registers it without running the
body. A class that does it composes at parse time too, and that compose runs
the role's body once, at the class's closing `}`, over the unit's lexicals in
their static state, as rakudo does. Neither holds a later `BEGIN` in the
BEGIN-time prologue any more.

The class's compose goes through the same path as a parse-time `BEGIN` whose
body is the role bodies: the closed analysis checks what they reach, the
unit's variables are bound to their unit-pad containers, and a replay binds
the unit's variables to those containers after the declaration. A body the
analysis refuses keeps the class's run-time compose, which stays a prologue
effect.

A run-time composition of such a role (a mixin, a pun, a class the parse did
not compose) runs the body the unit compiled, against the declaration site's
variables.

A top-level `sub` other than `MAIN` is also no longer parsed twice: the
check for a unit-scoped `sub MAIN;` gives up before parsing the routine, so
the parse-time effects in its body (a class's compose) run once.

Slice 2 of #20911 (ADR-20414, carrier #20166).
