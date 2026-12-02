# An `is rw` parameter binds a closure-captured caller variable directly

This is ADR-19693 stage 3c (#19693). Stages 3a and 3b made an `is rw`,
`is raw` or sigilless parameter bind the caller's own container, but only
when that variable was slot-only in the caller.

A variable a closure captured is different. It keeps an `Env` mirror for the
closure. For such a variable, the binder still took the by-name route:

- a cell filed under the caller's name;
- a writeback at exit.

Such a variable already lives in one shared cell (ADR-12529), and that cell
sits in both its slot and its mirror. The binder now checks that the two hold
the same cell. If they do, it binds the parameter to that cell. The caller's
slot and env are both left unchanged, so no reader goes stale and nothing is
written back at exit.

`t/routines/signature/rw-param-binds-caller-slot.t` covers closures reading
and writing the variable around rw calls, checked against rakudo.
