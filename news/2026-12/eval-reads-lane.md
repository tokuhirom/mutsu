# `EVAL` of an expression over variables costs about half

`EVAL '$x + 1'`, `EVAL '[1, 2, $n].sum'` and `EVAL 'f(3)'` declare nothing, yet each took and put
back snapshots of the caller's routines, types and documentation, and went through RakuAST and back.
A unit that only reads variables and calls routines and methods now skips those steps
([ADR-23291](../../docs/adr/23291-a-name-free-expression-eval-runs-without-unit-preparation.md), amendment 1). It is parsed, checked,
compiled and run as before, in the same frames.

`MUTSU_EVAL_LANE=off` sends every `EVAL` down the full path, to tell whether a difference comes
from the lane. Debug builds check after each such unit that the skipped rollback would have
changed nothing, and the nightly run compares the test files that use `EVAL` both ways.
