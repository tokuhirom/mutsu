# A required file's own `use` activates its slang for the rest of the file

A file loaded with `require` now compiles like a module: each `use` in it
loads as the parser reaches it, with the file as its importing unit, so a
slang that the used module defines (for instance through its `sub EXPORT`,
as BDD::Behave does) applies to the statements after it. Before, the file
was parsed with no compile-time loader, the slang was only defined at run
time, and a `statement` action read the main program's source instead of the
file's, so BDD::Behave spec files run by its runner failed with
"Undeclared routine" for every `let` name. A file whose parse ran a slang
action is not written to the require cache, as with any parse whose effects
the cache cannot replay.

Asking a module's scan for whether it defines a slang while that module is
still loading no longer caches the asking scan as complete, so a later
`use` of the module activates its slang again. Closes #22188.
