# A parametric role and a class that does it compose at parse time

A parametric role (`role R[$x] { ... }`) now composes at parse time when its
parameters resolve, as a plain role does. So does a class that does it with
arguments that reach nothing of the unit: literals, core types, and blocks
that read only their own `$_` or placeholders (`does R[1]`,
`does C[{ $^n * 2 }]`). A `BEGIN` after such a class is no longer held in the
prologue (#20911).

Only the first candidate of a role family composes at parse time, and no
class composes against a family of several. The unit's adoption gives a
composed class the methods of one candidate, matched by name, so a class
composed against another candidate would have taken the wrong bodies. A
parametric role declared through a custom HOW keeps its run-time compose.

A block argument with placeholders now counts as closed in the parse-time
compose checks: a block's placeholders are its own parameters.
