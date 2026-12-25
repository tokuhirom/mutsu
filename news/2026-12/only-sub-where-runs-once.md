# A sub's `where` clause runs once per call

The first call of a sub from a `.map` or `.grep` block matched the arguments
before it bound them, so a `where` clause or a default with a side effect ran
once too often, and a clause that reads an earlier parameter could see it
unset. The call now only binds (#23873).

`M::f("a")` with a wrong argument fails at run time with
`X::TypeCheck::Binding::Parameter`, as in Rakudo, not with the compile-time
error `Calling f(Str) will never work`.
