# A sub with a user-typed parameter stays on the light call path

`sub f(Trie $t)` used to leave the positional light call path for the general
binder on every call: no shape test answers whether a value is a `Trie`, so
the light path's gate refused any parameter typed with a user class or role.
A call cost ~32k instructions against ~4.5k for the same sub without the type.
Methods were not affected; their fast binder already checked such parameters
through a per-routine cache.

The sub now does the same (ADR-22584, slice 1). The general binder, which
resolves the parameter's type in the callee's own scope, records that
resolution in the routine's parameter type cache for the current registry
generation. A later call takes the light path when that entry is current and
the instance type-check memo already says `True` for each user-typed
argument; both are reads that look at no scope, so a caller's own lexical
class of the same name cannot leak into the callee's signature. Anything
else (a cold cache, a class the memo has not seen, a failing argument) goes to
the general binder, which answers it as before and fills what was missing.

`sub f(C $x) { $x }` called in a loop: 32.1k → 8.9k instructions per call
(callgrind, profiling build). `MUTSU_TYPE_SITE_CACHE=off` turns it off.
