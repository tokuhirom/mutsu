# A role attribute's `is default(...)` argument is evaluated once

`role R { has $.a is default([]) }` evaluated the argument again for every
`.new` of a class composing `R`, so side effects repeated and no two instances
shared the value (#23061). It is now evaluated once, at the role's
declaration, unless it names something only composition binds (a type
parameter, `::?CLASS`, a type of the role body) or a lexical variable.
