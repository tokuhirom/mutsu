# `Scalar.of` and `Scalar.name` are method-table rows

A reflected container (`$x.VAR`) answered `.of` and `.name` from by-name
intercepts in the VM's call-method ops. They are now owner-only rows of
`Scalar` (ADR-21132 slice 5, D6 condition 2), reached by the ops through the
`Scalar` owner of a `ContainerView` receiver, whatever the method's name.
`Scalar` joins the Rakudo method-table snapshot (regenerated on rakudo 2026.11;
only the `Scalar` owner is new).

`$x.VAR.^find_method('of')($x.VAR)` used to answer the type's name as a string
(`Int`); it now answers the type object, `(Int)`, as in Rakudo.

Part of #11276 and #21132.
