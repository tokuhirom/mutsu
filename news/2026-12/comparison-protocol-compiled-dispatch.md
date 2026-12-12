# Comparison operators call object methods through the compiled resolver

Some comparison operators call methods on the objects they compare. `==` and `!=` on two
objects numify both through `.Numeric`, `cmp` reads an `is Range` instance's own `min`, `max`
and `excludes-*`, `eqv` of two instances compares their `.raku`, and smartmatch calls a user
`ACCEPTS`. Each of these used to call the method by name through the runtime dispatcher. They
now dispatch through the compiled method resolver, so multi, inherited and role-supplied
candidates run as compiled bytecode through the method caches. The slow-path ratchet drops by
eight call sites. Part of #20195.
