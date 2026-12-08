# A module's role published through a nested class name

`unit module M; role Opt { }; class Opt::Flag does Opt { }`: rakudo installs
`Opt::Flag` under the `Opt` the module sees, the role `M::Opt`, and after
`use M` the bare `Opt` names that role. mutsu resolved `Opt::Flag` but not
`Opt`, so a type constraint written `Opt` named nothing and rejected every
`Opt::Flag` stored under it. A type declared at a module's top level under a
compound name now also publishes the name's head to the module's importers,
when inside the module the head names one of the module's own types (#20505).
It uses the same publication table as the published outer package (#13940).
A module that declares no nested name keeps its role to itself, as on rakudo.

Getopt::Advance types `has Option @.options` this way, so building any option
set failed.
