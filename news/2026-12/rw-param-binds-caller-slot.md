# An `is rw` parameter binds the caller's variable, not a copy written back at exit

ADR-19693 stage 3a (#19693). Take a `$` parameter marked `is rw` or `is raw`
whose argument is a variable of the calling routine. The general binder serves
signatures the light paths decline, such as one with a slurpy or a multi
candidate. It used to:

- bind the parameter to a cell it filed under the caller's variable name, in
  its own `Env`;
- queue a by-name writeback of the parameter into that variable for the exit.

Now it binds the caller's container itself. The call-frame record names the
caller's code and slot window, so the binder promotes that slot to a shared
cell in place and binds the parameter to it. Nothing is queued for the exit:
the callee writes the cell, and the caller reads it on its next local read.

The record is trusted only when everything it says agrees with the argument:

- the caller's code names the slot;
- the record's region is exactly the caller's frame;
- the slot holds the very value the argument carries;
- the variable has no `Env` mirror, and the local-read fast path is in use.

Anything else keeps the by-name route, as do sigilless parameters, the topic,
and dynamic and term sources. Those come in stage 3b.

`t/routines/signature/rw-param-binds-caller-slot.t` pins the rakudo cases on
this binder:

- a write seen during the call;
- a write kept after `die`;
- a write through a closure the callee returns;
- a write from a `start` block;
- multi candidates and `is raw`;
- recursive relays;
- the caller's type constraint.
