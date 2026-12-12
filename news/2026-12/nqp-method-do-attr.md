# A `Method` object's `$!do` is reachable through `nqp::getattr`

`nqp::getattr($method, Code, '$!do')` answered `Nil` for a `Method` object
from `.^find_method` or `.candidates` unless a body had been bound to it, so no
`nqp::` op taking a `$!do` handle (`getcodename`, `p6staticouter`, ...) could
reach a method (#21190). It now answers the method's own body as a direct code
object, as it does for a `Sub`: named as the method, run with the invocant
first.

A method body is compiled as a closure inside a compiler that only hosts it, so
its static descriptor (ADR-21159) had an extra unnamed level; that host now
shares its descriptor with the body, and a method's static outer is the code
its class was declared in (`docs/rakudo-divergences.md` D7 records that rakudo
names the class body block first).
