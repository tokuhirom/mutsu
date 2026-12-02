# Routine traits in class and role bodies see the unit's constants

`NativeHelpers::CStruct` declares `constant stdlib = ...` at module scope and
uses it in a sub inside a parameterized role:
`sub calloc(size_t, size_t --> Pointer) is native(stdlib) {*}`. In mutsu,
`stdlib` there read as `Any`, or as the bareword's own spelling inside a
module. So `use Touch` died trying to load `libstdlib.so`.

A role is registered twice. The first registration is a hoisted
forward-reference pass at the head of the unit, which runs before the unit's
constants, BEGIN blocks and other compile-time lexicals exist. The second runs
in source order. The hoisted pass already registered the role body's subs with
their user traits applied, so every trait argument read `Any`. A sub with a
user trait now registers only in the in-sequence pass, which is what the hoist
of a plain sub already did.

That hoisted registration also explained why a class-body sub seemed to lose
its trait. A role's `sub q` registered at the head of the unit replaced the
class's `q` of the same name.

A trait on a role's method that wraps it now reaches the method callers get.
The wrap was recorded under the role. A class composing the role, and the
role's pun (`S.new.m`), now find it there. #19944.
