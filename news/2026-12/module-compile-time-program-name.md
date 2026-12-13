# A module's compile-time code sees its own file as `$*PROGRAM-NAME`

A module's `constant` initializers and BEGIN blocks read `$*PROGRAM-NAME` and
`$*PROGRAM` as the importing program's, and a value computed from them could
then be kept in the precompilation cache, so FindBin's `IS-INTERACTIVE` was
whatever the first program to load it was (#21922; FindBin and
FileSystem::Parent failed in the ecosystem sweep after an earlier `-e` load).
As in rakudo, where a module compiles in its own precompilation process,
compile-time code of a module now sees the module's absolute path; its mainline
and routines still see the importer's.
