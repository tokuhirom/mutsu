# Method calls on a type object take the planned method frames

A user method called on a class's type object (`Maker.make("x")`, a class
method, a custom constructor's helper) used to skip the plain-method lane and
the method-call plan, which both required an instance receiver. Each such
call walked the opcode's whole probe stretch and then the general fast binder.
That cost about 18k instructions per call.

Type objects now share both. The lane key already carried a type-object
marker for private calls on a type object; public calls use it too, at the
early and the late gate. A plan is decided for a type-object receiver the way
it is for an instance. Two refusals guard it: a body that reads attributes
does not take the slot frame, and no method kernel runs (both read the
receiver's attribute cell, which a type object does not have), so an
attribute read still raises the type object's error.

`C.make($x)` with an empty body went from 2.11 µs to 0.70 µs per call on the
release build. Rakudo takes 0.85 µs.
