# A bundled module has one path spelling

The bundled module directory found next to the binary was used as spelled,
`target/release/../../modules`, while a `use lib` of the checkout's
`modules/` named the same files without the `..`. The module bytecode cache
compares the unit's path, so loading a bundled module (`YAMLish`) under one
spelling and then the other recompiled it every time. The directory is now
canonicalized when it is found. `bench-yaml-parse` measured in a run that
also loads `bench-yaml-parse-big` matches its solo count (130.8M vs 131.1M
instructions); before it measured a recompile (#20092).
