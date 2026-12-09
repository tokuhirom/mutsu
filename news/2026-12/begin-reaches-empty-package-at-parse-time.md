# An empty `package` or `module` composes at parse time

A `package` or `module` declaration never composed when the parse closed it
(only classes and roles did, ADR-19959), so a later `BEGIN` that named it
(`package P { }; BEGIN P.WHO<Foo> := 1`) was refused by the parse-time loader
and kept in the BEGIN-time prologue, holding back every later `BEGIN` of the
unit.

A `package` or `module` with an empty body, plain or `my`, now composes at
parse time as rakudo composes it: a plain one under its name, a `my` one under
its declaration-site key, which the `BEGIN`s of its scope bind the name to. Such
a `BEGIN` runs when the parse reaches it, and what it binds in the package's
stash is what the program reads. `my $u = 1; package P { }; BEGIN P.WHO<seen>
:= $u.raku; say P::seen` prints `Any`, as on rakudo.

A package whose body declares something (an `our sub`, a nested package) still
waits for the compose to install its routines (ADR-20414 B1, #20166).
