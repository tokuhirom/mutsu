# A `my enum` is made at parse time for a later BEGIN

A plain `my enum` (named, auto-numbered values, no base type, role or export,
outside any package) is now made when the parser reaches it, at the program's
top level or in a block or routine, as rakudo makes an enum when it parses
one (ADR-20414, #20166). The parse registers the enum's shared part under the
name its run-time registration uses, and records its type and value names as
lexicals of the declaring scope. A later parse-time `BEGIN` of that scope
binds them for its run, so `sub f { my enum E <a b>; BEGIN say b.value }`
runs at parse time instead of staying in the prologue, and no longer holds
every later `BEGIN` of the unit in the prologue with it. The names never
reach the unit's env. A nearer enum the parse did not make hides an outer
one's values of the same name.
