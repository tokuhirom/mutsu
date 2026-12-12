# A `unit module`'s value BEGIN over one of its variables runs at the parse

In a `unit module` (or `unit package`) body, `my $c = BEGIN $n` over one of
the module's own variables was kept in the module's prologue, and with it
every later `BEGIN` of the module ran again on every load. The parser treated
the `unit` package body as a nested scope, so the module's variables — which
it does record in the unit pad — did not count as the unit's.

A `unit module` / `unit package` body is now the unit's top level for this
decision, as a unit without `unit` is; a `unit class` / `role` / `grammar`
body, which runs as the type's body, keeps the old route, so its variable's
container stays the one the class body binds (#21466).
