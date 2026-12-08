# A lexical `&start` or `sub start` no longer shadows the `start` prefix

`start { ... }` was parsed as a call of the routine named `start`, so a
`my &start` in scope -- even an undefined one, as in Concurrent::File::Find's
`my &start = -> (&c) { c } if $no-thread;` -- or a user `sub start` took the
prefix over, and the module's tests died with "Unknown function: Callable".
In rakudo no declaration shadows a statement prefix.

The prefix now compiles to its own `StartPrefix` op, which calls the builtin
directly, ahead of the lexical and routine lookups (#20441). `start(...)`
written with no space is a routine call, as in rakudo.
