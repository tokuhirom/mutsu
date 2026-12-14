# `&::($name)` finds a routine a cached module deferred

Since ADR-21203, a module served from the precompilation cache registers its
plain routines on the first lookup of each name. The indirect code lookup
`&::($name)` read the function table without registering first, so on a warm
run it missed the routine: ProcStats' `&::('extract-' ~ $*KERNEL.name)` died
with "Unkown handler: 'extract-linux'" on every run after the first, and the
REA-only sweep counted ProcStats as a regression. The lookup now registers the
deferred routines under the name first, as a literal `&name` does.
