# A closure keeps a trait-hooked Scalar's container

A parse-time `BEGIN` replay binds a variable to the pad container its trait
handlers ran against (`$w := <container>`). The compiler counted that bind as a
later rebind, so the first closure created over the variable wrapped the
container in a fresh binding cell. A custom Scalar descriptor bound by the
trait (ADR-20492) then disappeared: neither the closure's stores nor the
frame's own later stores reached the descriptor, and `$w.VAR` named a
different container after the closure was made.

A bind to a literal container is now treated as the replay's adoption of the
pad container, not as a rebind. `my $w is traced = 1; my &c = { $w = 3 }`
traces both stores and type-checks the closure's, as on rakudo (#21329).
