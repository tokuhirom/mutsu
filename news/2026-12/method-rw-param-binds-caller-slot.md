# A method's `is rw` parameter binds the caller's variable too

ADR-19693 stage 3c (#19693). Stages 3a and 3b made an `is rw`, `is raw` or
sigilless parameter of a sub bind the caller's own container. The general
binder found the caller's slot through the argument's `VarRef`. A method
argument carries no `VarRef` slot, so method calls kept the by-name route:

- a cell filed under the caller's variable name;
- a writeback at exit.

The method call site already records which caller slot each argument came
from (its argument-source slot map). The binder now falls back to that map.
The same trust checks against the call-frame record decide whether the slot
is promoted in place:

- the caller's code names the slot;
- the slot holds the value the argument carries;
- the local-read fast path is in use.

`t/routines/signature/rw-param-binds-caller-slot.t` adds the method cases.
Each was checked against rakudo:

- an `is rw` write;
- a sigilless write;
- a write seen during the call;
- repeated calls;
- a sigilless parameter bound to a value staying readonly.
