# A loaded `use` takes its type names from the loaded module

When the parser has already loaded a `use`d module, it now learns the type
names that module made visible from the loaded unit itself, as it already
did for routines, instead of from a textual scan of the module's source
(ADR-17558 plan A.3). The scan over-approximated: it also offered `EXPORT`
stash names, dependency types and lexical `my class` names. A qualified class
whose head is an outer package, such as `class X::Imported::Boom` inside
`unit module M`, is named the way rakudo installs it, so
`when X::Imported::Boom { ... }` in the importer still parses.
