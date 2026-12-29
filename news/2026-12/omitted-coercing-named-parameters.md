# Calls that omit a coercing named parameter stay on the fast path

`sub f($t, Real() :$value = 1)` called as `f($t)` went through the general
parameter binder, about 2.5 µs for each omitted parameter, although the same
call with `:value(2)` did not. An omitted parameter whose type is a coercion to
a core scalar type now binds its constant default, the value of an earlier
parameter of the same type, or its type object on the light call path, and such
a sub can run as a specialized body.

A call of a native (C) function also no longer makes a system call of its own to
wake a garbage collector that is not waiting.
