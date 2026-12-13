# An `our` variable's trait hooks the package's container

A user variable trait that binds a custom Scalar descriptor onto an `our`
scalar in a package body now sees the body's assignments even when a later
unit-level declaration also applies a user trait (#21872):

```raku
module M { our $in is traced = 3 }
my $later is traced = 1;     # $in's descriptor sees 3 again
```

The later trait keeps the unit's BEGIN work in the prologue, which splits
the package body in two. The body's run-time part applies the trait again,
and it hooked a fresh copy of the variable while the body stored into the
package's own container. It now hooks the package's container.
