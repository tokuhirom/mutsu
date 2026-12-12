# A precompiled module's plain routines register on first use

When a module is served from the precompilation cache, its plain
package-qualified `sub` declarations are no longer registered while the
module's mainline runs. Each one is recorded as a pending registration under
its base name and registered by the ordinary `RegisterSub` code the first time
name resolution asks about that name: a call, a `&name`, a bareword, or a
declaration sharing the name. A routine the program never touches is never
registered.

Whole-table readers that need definitions (`EVAL` setup, package and pseudo
stashes) register everything that is pending first. Existence probes and
prefix scans count pending keys. The function table's accessors assert in a
debug build that no read sees a base name with a pending registration, so a
read site that skipped its materialization point fails as a located panic.
`MUTSU_EAGER_REGISTRATION=1` restores eager registration.

This is slice 1 of ADR-21203 (amending ADR-19845, #19845). Multi candidates,
exported routines and import aliases follow in the next slices.
