# A precompiled module's multis and exported routines register on first use

ADR-21203 slice 2. A module served from the precompilation cache now defers
its `multi` candidates and its `is export` routines too, not only its plain
private subs. A multi family registers together, by the ordinary
registration code, the first time its name is looked up. An export's tags,
which `import_module` validates against, are recorded when the declaration
runs; its `EXPORT::<tag>::name` aliases are installed when it registers.
`use Test` now defers 194 registration ops instead of 6. The import still
registers each family it imports; slice 3 replaces that with pending import
aliases.

A replay now runs in the context the declaration was deferred in (the unit's
top level: no routine or block frame, outside any `EVAL`), and only top-level
declarations defer. Replaying a plain sub from inside a routine made it look
block-lexical, and a later `EVAL` then hid it. A scope restore also keeps a
registration the scope materialized instead of reverting it to pending.

The work exposed an unrelated bug in the method-call plan (ADR-15737 D1). It
recorded a private method whose winner depends on the calling class (#18831),
so after any registry write a plan recorded by a subclass's own `self!m` could
answer a parent method's call on the same receiver. Such calls are no longer
planned.

`MUTSU_EAGER_REGISTRATION=1` still restores eager registration.
