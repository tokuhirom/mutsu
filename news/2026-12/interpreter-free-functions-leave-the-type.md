# 1,664 functions that never used `self` are no longer `Interpreter` methods

Many functions in `impl Interpreter` blocks took no `self` at all: string helpers, name
normalizers, small table lookups. They were associated functions only because of where they were
written, and every caller spelled them `Self::f` or `Interpreter::f`. They are now plain free
functions in the module that already held them (1,078 under `runtime`, 577 under `vm`, 9 under
`trir`), and callers name the module path or, in the same file, just `f`. No behaviour changes.

About 430 stay where they were: functions that name `Self` as a type, the public API, names that
appear twice, and functions in modules that callers in other directories cannot reach.

This finishes the method half of ADR-10779 D1. What is left on `Interpreter` reads the frame or
more than one subsystem holder, which D1 keeps on `Interpreter` on purpose.
