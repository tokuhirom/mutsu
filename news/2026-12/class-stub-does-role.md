# A class stub's `does` roles compose with the real declaration

`class C does R { ... }` followed by `class C { }` now composes `R` into the
real class, as rakudo does. Before, the stub tried to compose the role on the
spot, which failed when `R` was itself still a stub ("No matching candidate
found for the parametric role"), and a real declaration composed at parse
time lost the stub's roles altogether. The stub now hands its roles to the
real declaration. ScaleVec::Network, which forward-declares a role and a class
that does it, loads again (#21790).
