# A code variable is visible in its own initializer

`my &abs = sub ($n) { $n ?? abs($n - 1) !! 'done' }` called the core `abs`: the closure was compiled
before the variable existed, so its name fell back to the core routine. With a name that is not a
core routine the call only worked while the variable was reachable by name. Now the declaration comes
first, in every form: `my`, `our`, `state`, `constant`, `:=`, `my (&f, $x) = …`, `if (my &f = …)` and
the default of a parameter (#24929).

Also fixed on the way:

- `state $f = sub { $f(…) }` and `sub f($g = sub { $g(…) })` read `Any` in the closure.
- `my &foo = &foo` is refused, as rakudo does (`Cannot use variable &foo in declaration to
  initialize itself`).
- With a `my &plan` around it, a block's own `use Test` did not provide `plan`; in an `if`, a loop or
  a routine it died with "Redeclaration of routine 'plan'".

`RakuAST` lookups follow Rakudo 2026.12 in more places: `resolved-value` of `@a`, `%a` is an empty
array or hash of the declared type, of `$x is default(4)` the default, of a native scalar `Mu`; and
`self`, `&?ROUTINE`, `$?CLASS`, `$?ROLE`, `$?PACKAGE`, `$?BITS` and `$?NL` have a `resolution`.
