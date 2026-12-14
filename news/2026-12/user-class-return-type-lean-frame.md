# A method returning a user class runs in the lean frame

A method whose return type names a user class (`method me(--> Node) { self }`)
never took the lean method frame: `lean_frame_eligible_with` admitted only the
literal definite specs and, since #22209, the builtin value types. Such a method
went through the general fast binder on every call, and its method-site cache
entry replayed the full dispatch tail.

The lean frame now also admits a return spec that names a registered class
(no role, subset or enum) that nothing in the owner's scope renames, the same
condition a lean parameter's type meets. Its finalize passes a plain instance
of exactly that class without the full return check. A subclass instance, a
type object, `Nil`, a `Failure`, a container and anything else go through the
full check, so a wrong return value still dies on every call.

A `method me(--> Node) { self }` call in a loop drops from about 13.2k to 8.8k
instructions per call (callgrind slope). The same method without a return type
costs 6.8k.
