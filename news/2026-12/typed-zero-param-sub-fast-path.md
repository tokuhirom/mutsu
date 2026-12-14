# A parameterless sub with a return type takes the fast call path

A sub with no parameters and no return type runs through the fast call path,
which skips the full path's frame bookkeeping. Declaring any return type
(`sub f(--> CArray[Str]) { ... }`, `sub mk(--> Foo) { ... }`) sent every call
to the full path instead, so the return type cost more than its check.

ADR-21102 §2.5 lets such a routine take the fast path once its return type is
a per-routine constant: when the spec names nothing an activation binds
(`return_spec_capture_free`), the fast path resolves it through the routine's
own cache, in the routine's package and env, and finishes the result exactly
as the full path does. An explicit `return` reaches the check with its origin,
a natural completion that ends in a `Proxy` is FETCHed once, and a definite
spec (`--> Nil`) still yields its value. A spec that may name a type capture
keeps the full path.

The #21102 repro (200,000 calls each of `sub f(--> CArray[Str])` and the same
sub without a return type) went from 1.24-1.31x to 1.04-1.09x of the untyped
loop on a release build, and the typed call from 75.5k to 66.8k instructions.
