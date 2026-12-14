# A Method-object call replays the plain call's plan

`$obj.$meth(...)` and `$meth($obj, ...)` on a Method object of a user class
re-resolved the owner-bound name and ran the method through the general
resolved-method runner on every call. When the receiver's own resolution of
the name is the object's declaration, the call is the plain call
`$obj.m(...)`, so it now replays that call's method-call plan: the lean or
slot frame, no re-resolution (ADR-12875 D5). An ancestor's Method object
called on a subclass that overrides the method, a private method, a multi
candidate and a wrapped object keep the owner-bound path.

Per call (callgrind, release): `$o.$m(1)` 35.9k to about 16k instructions,
`$m($o)` with no arguments 33.7k to about 9k. AttrX::Mooish calls every lazy
builder this way (`invoke-opt`).
