# A routine that composes a role onto a caller's Array writes nothing back

A parameter that still holds the caller's very Array or Hash node (`@a`, `%h`
or `$v is raw`) no longer writes back to the caller's variable by name when
the routine returns. The node is shared, so every write already reached it.
A method call on a composed Array (`@a.^name` after `@a does R`) also leaves
the variable bound to the node. It used to wrap the variable in a new cell
around the mixin view, which #21224 had removed elsewhere. Neither change is
visible to a program; they remove 20 of the 90 by-name writebacks a whole
`t/` run performs (#20967).
