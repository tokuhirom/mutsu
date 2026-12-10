# A role attribute mixed into a routine is a container

A role mixed into a routine (`&foo does R`) keeps its attributes in the
mixin's own storage. Inside the role's methods, `$!v` read for an `is rw`
argument or a `:=` bind came back as a plain value, because the promotion to
the attribute's container (`try_promote_attr_container_named`) only knew
instances and `Proxy` subclasses. So `f($!v)` with `sub f($x is rw)` dropped
the write, and `my $c := $!v; $c = 8` died with "Cannot assign to an
immutable value" (#20926). Rakudo writes through both.

The promotion now also handles a mixin `self`: it finds the attribute where a
plain `$!v` read or write finds it (`with_self_attr`) and promotes that entry
to its shared cell. The cell carries the declaring role's type and its
`is default(...)`, which for a role on a routine is the role's own deferred
expression, since there is no consuming class to copy it onto.

NativeCall's `role Native` is the real user: it passes its `$!variadic` to
`param_list_for(..., $variadic is rw, ...)`. That call was also the largest
remaining source of by-name rw writebacks in ADR-19693's drain narrowing
(274 of about 680 over the whole `t/` suite); with the container passed,
it queues none.
