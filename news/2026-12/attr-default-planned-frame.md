# Classes with `is default` attributes keep the planned method frames

A method call on a class that declares any attribute `is default(...)` used to
be refused by the lean and slot method frames: those frames did not register
the attribute defaults that `.VAR.default` and a `Nil` store read inside the
method body. Such a class therefore took the general fast binder on every
call, and its calls never got a method-call site cache entry either. Text::CSV's
`CSV::Field` declares several defaulted attributes, so every field
operation paid for it.

The registration now lives in one helper (`vm_method_attr_defaults`). The fast
binder and a planned call's lean and slot frames all use it, and it is skipped
while the class pair's last registration is still current. A plan records
whether its classes have defaults at all, so a class without them pays
nothing. A zero-argument accessor-like method on a class with defaulted
attributes went from 1.38 µs to 0.56 µs per call (release build).
