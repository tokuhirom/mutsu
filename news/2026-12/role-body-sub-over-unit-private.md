# A role's body sub stays its own after a parametric role's composition

A sub declared in a role's body belongs to that role. But once a parametric
role `P[::T]` in the same compunit was composed, its body sub `q` answered
every bare `q()`, and every `&q`, in the compunit. That included the methods
of another role that declared its own `q`. A trait that wrapped either sub
seemed to wrap both.

A parametric role's composition files its body subs as routines private to
the compunit, keyed by bare name. That table was asked before any package. A
routine that the executing package declares itself lives in an inner scope
and is now found first. A punned role's method runs under `GLOBAL`, so the
executing routine's own packages are asked too. #19979.
