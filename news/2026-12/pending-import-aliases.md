# `use` of a precompiled module imports its routines on first use

ADR-21203 slice 3 (§2.4). A precompiled module now defers the registration
of its routines, so they no longer register while its mainline runs. A
program's top-level `use` of such a module no longer registers each exported
family just to copy its candidates. It records a pending import alias under
the importer's base name instead. The first lookup of the name registers the
family and then runs the same import step `import_module` would have run
(`import_routine_family`, now split out of it), in the import's captured
context.

An import is recorded as an alias only when the import step provably writes
nothing but the family's own function-table entries. That excludes a family
with a `proto`, an operator, an exported token or a trait-modified value, and
any import inside a module load, a block, a routine, an import scope or a
lexical import capture. A nested module load hides the program's pending
aliases along with its materialized top-level routines, and a scope restore
keeps whatever a replay installed.

`MUTSU_EAGER_REGISTRATION=1` still restores eager registration and import.
