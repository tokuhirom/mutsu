# EVAL's rollback skips the type tables the unit did not write

A string `EVAL` restored every role and class table and re-set the environment entry of every
registry type name after each unit, about 1.4M instructions per call even for `EVAL '1 + 2'`,
because the registry holds ~490 builtin types. The rollback now compares each snapshotted
copy-on-write table with the live one and skips the tables the unit did not write; the
environment's type entries are restored from what the unit's own tier changed. The
arithmetic `EVAL` of #22586 went from 3.53M to 2.12M instructions per call
(ADR-22586 D1). `MUTSU_EVAL_FULL_RESTORE=1` turns the fast path off.
