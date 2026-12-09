# A private call on a type object takes the plain-method lane

The plain-method lane caches, per `(class, method, argument shape)`, that the
long stretch of receiver probes in front of a method dispatch (native-method
tables, built-in shadowing checks, accessor probes) declined the call, so a
repeat call skips straight to the user method. It admitted only instance
receivers. A private call made from a class method — `self!p` inside `C.m`,
where `self` is the type object — therefore walked the whole probe stretch on
every call before reaching the private-dispatch arm.

The lane now also admits a private (`!`-spelled) call on a type object, keyed
apart from the same call on an instance by a marker, so the two never share a
verdict. No probe claims a `!`-spelled name, and the type-object guards read
only the class and the method name, so the verdict is as class-keyed as an
instance call's.

On `roast/S12-methods/private.t`'s hot block (a role's `method m` calling
`self!p` 26 times per call, `C1.m for ^N`), callgrind slope over N = 400 ->
2,000: **596.6k -> 430.6k Ir per `C1.m` call (-27.8%)**. Refs #7573.
