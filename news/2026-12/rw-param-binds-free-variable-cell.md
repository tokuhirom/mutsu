# An `is rw` argument that is a free variable binds its captured cell without a writeback

ADR-19693 stage 3c (#19693) covers calls such as `{ inc($i) }`, where a closure
passes one of its free variables to an `is rw`, `is raw` or sigilless
parameter. The general binder already bound the parameter to the variable's
shared cell whenever the caller's environment held one. It also queued a
by-name writeback of the parameter into the variable for the call's exit.

That writeback did nothing useful. The compiler had proved that the variable
is not a local of the calling code, so there is no slot to resynchronise. The
variable lives in the cell, and the parameter is that same cell. The binder
now queues no writeback in this case.

When the caller's environment holds the free variable as a plain value
instead, there is still no cell, so that case keeps the by-name route.

`t/routines/signature/rw-param-binds-caller-slot.t` adds free-variable cases
checked against rakudo:

- repeated calls;
- a write kept after `die`;
- a method `is rw` parameter.
