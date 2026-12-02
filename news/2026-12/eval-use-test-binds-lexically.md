# An `EVAL`'d `use Test` binds in the EVAL's import set

An `EVAL`'d unit's top-level `use` is lexical to the EVAL, so it binds in an import set of the EVAL unit's own (ADR-8751). `Test` was the exception. The EVAL unit's sets were derived with the rule for a *program's* top-level `use`, which keeps `use Test` on the routine registry. So every `EVAL q[use Test; ...]` aliased Test's routines into the registry and rolled them back when the EVAL returned: 73 registry writes per EVAL.

The EVAL unit now uses the block rule, which binds `Test` and `Test::*` in the set like any other module. The behaviour is unchanged and still matches rakudo:

- a closure the EVAL returns keeps Test's routines;
- a routine written outside the EVAL does not see them;
- neither does code after the EVAL.

The registry writes of `EVAL q[use Test; ok 1]` drop from 73 to 2.
