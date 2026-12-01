# Role-composed `DESTROY` runs under v6.d

An instance whose class only received a `DESTROY` submethod from a role was
queued for destruction, but the v6.d destruction pass did not call the role's
submethod. The same instance now runs that `DESTROY` when collected.

A class's own `DESTROY` continues to override the role's submethod under
v6.d. Under v6.e, both continue to run in the established order.

Fixes #19513.
