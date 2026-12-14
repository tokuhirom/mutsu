### A package body's scalar stays assignable after a BEGIN reads it

In a `package` or `module` body, a `BEGIN` that read or assigned one of the
body's own `my` scalars (`package P { my $p = 1; BEGIN { $p }; $p = 3 }`)
made the body's later assignment to it die with "assign requires a concrete
object" or "Cannot assign to an immutable value". It now assigns as on
rakudo (#20022).
