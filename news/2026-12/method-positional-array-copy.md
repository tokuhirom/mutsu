# Methods with a positional `@x is copy` parameter take the fast frames

`method eval-integrand(@point is copy)` was bound by the general parameter binder on every
call, because of its one copied parameter. Such a method now runs on the light method frame,
and its body can be compiled by the specializing tier (ADR-22739), where the copy is an Array of
the run's own. `with $!attr` also no longer stops a compiled body when the attribute is an
`is rw` one or holds only its class's type object.
