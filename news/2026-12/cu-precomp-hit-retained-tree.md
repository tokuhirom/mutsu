# A warm module load builds `$*CU` from the tree its compile retained

A module's precompilation entry now stores the source-syntax tree the
module's compile retained for `$*CU`. A later load that hits the entry builds
`$*CU` from that tree instead of parsing the module's source again. Before
this, the parse lost `$*CU` whenever the source alone does not parse, so a
module whose `CHECK` read `$*CU` and that used an operator named by an
imported `sub EXPORT` died on every warm load with "Dynamic variable $*CU not
found" (ADR-17558 §7.25, #17558). A precompiled module's `CHECK` should not
run again at all on a warm load, as in rakudo; that is #21345.
