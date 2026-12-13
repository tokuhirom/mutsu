# A class stub's `is` parent reaches the real declaration

`class C is P { ... }` followed by `class C { }` now inherits from `P`, as in
rakudo: the stub's parents apply to the type, and the real declaration
composes with them. When the real declaration names parents of its own, the
stub's come first in the MRO. Before, the parent was dropped and `C.hi` died
with "No such method". (#21975)
