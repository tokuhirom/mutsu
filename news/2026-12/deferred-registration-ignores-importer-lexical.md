# A cached module's routine no longer collides with an importer lexical of the same name

A module served from the precompilation cache registers its plain routines
lazily, on the first lookup of each name (ADR-21203). That replay runs in the
scope that did the lookup, so when the importing program had its own
`my &publish`, replaying the module's `sub publish` saw that lexical and died
with "Redeclaration of routine 'publish'" on every warm run, while the cold run
worked. An `&name` visible during a replay belongs to the caller and is never a
declaration of the replayed unit, so the replay now skips that lexical
redeclaration check. The module's own call to `publish` reaches its own sub,
and the importer's `&publish` stays untouched (#21547).
