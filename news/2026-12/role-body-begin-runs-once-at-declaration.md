# A role body BEGIN runs once, as the role is declared

A `BEGIN` written in a role body that the parse does not run (it reads
`$?ROLE`, or an earlier role keeps it in the prologue) stayed in the role's
body, which runs once per composition. So it ran once per class that did the
role (four times in one repro), and never for a role nobody composed. rakudo
runs it once, while it parses the role.

Such a `BEGIN` is now its own kind of deferred role-body statement. It is
compiled in the role's package, reading the declaring scope's lexicals as a
class body statement does, and runs once when the role is declared, with
`$?ROLE` naming the role. Composition skips it, and a role declared in a
routine runs it on the first call only. A role whose body keeps a `BEGIN` is
declared in the unit's prologue, as a class with a body `BEGIN` is, so the
`BEGIN` runs ahead of the mainline.

Closes #21001. Filed #21005 for a routine `BEGIN` that loses its write to a
unit scalar behind a kept role `BEGIN`.
