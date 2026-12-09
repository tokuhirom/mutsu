# A BEGIN may call an `our sub` of a package declared ahead of it

A `package` or `module` whose body declares only plain, closed `our sub`s is
now made at parse time, its routines installed in its stash, so a later
parse-time `BEGIN` calls one by its qualified name, as rakudo does
(`package Q { our sub x { 7 } }; BEGIN say Q::x()`; ADR-20414 B1, #20166).
This holds for such a package at the top level and in a routine or block.
The unit's own run adopts each installed routine (`parse_installed_subs`),
so it is not declared a second time. A routine that reaches anything of the
unit beyond core names keeps the package's run-time registration, and the
`BEGIN` stays in the prologue. Before this change any package with a body
was left to the run, so such a `BEGIN` waited for the prologue.
