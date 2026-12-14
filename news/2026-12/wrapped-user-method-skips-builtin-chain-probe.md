# A wrapped user method no longer probes the built-in wrap chain twice per call

Every call of a wrapped user method (Method::Protected's `is protected`, any
`.^find_method('m').wrap(...)`) asked twice whether a *built-in* method of
that name was wrapped. The probe walked the receiver's MRO for a chain,
found the user method's own chain, cloned it, and only then asked whether
the class declares the method itself, which made it drop the clone. The
user-method question now comes first, so the chain is never looked up or
cloned for a class that declares the method.

A call of a wrapped method costs about 6% fewer instructions (callgrind,
65.0k to 61.2k Ir per call of `method m() { 1 }` wrapped by
`my method (|c) { callsame }`). Refs #12875.
