# An imported short name of a qualified enum as a parameter type

`enum LogP6::Level is export` imports the short name `Level`, as Rakudo's
`is export` installs a declaration under its last name segment. mutsu bound
`Level` at run time, but the check that runs before the unit (unknown
parameter types) only knew the qualified spelling the module's export stash
keeps, so `sub f(Level $x)` died with `Invalid typename 'Level' in parameter
declaration.` The import set now carries the short name beside it.

An omitted optional `Level :$level` parameter now binds the declared
`LogP6::Level` type object rather than one named `Level`, so it passes a
`LogP6::Level`-typed attribute's check in a module where `Level` is not
imported. LogP6 relies on both.
