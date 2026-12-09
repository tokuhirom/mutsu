# A constant in a package body can name its own package at parse time

A computed constant or `BEGIN` in a package body that names the package itself
(`class P { constant K = P.^name ~ '!' }`) now runs at parse time (ADR-20414,
#20595). As rakudo's `$*PACKAGE`, the package's stub type object exists while
its body is parsed: the loader accepts the names the enclosing packages go by
there (each one's short and full name) and binds them to their stubs for the
run. Before, the loader refused such a constant and it stayed in the BEGIN-time
prologue, holding back every later `BEGIN` and computed constant of the unit.
