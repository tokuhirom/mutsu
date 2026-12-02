# `{ $_ }($a)` hands back `$a`'s own container

This is part of #17134 and ADR-19693 §1.2. A bare block binds its implicit
`$_` raw to its argument, so calling `{ $_ }` on a variable returns the
variable's own container.

Before this change, mutsu aliased the topic only to a cell it found in the
caller's `Env` under the argument's name. A routine's slot-only local has no
such cell, so the topic got a fresh container:

- `my &id = { $_ }; id($a) =:= $a` was False;
- after some earlier call had promoted `$a`'s slot, the same expression turned
  True.

The block call now binds the topic through the call-frame record, as an
`is rw` parameter does since stage 3a. The caller's slot is promoted to a
shared cell in place, and the topic aliases that cell. Nothing is installed in
the caller's env or written back by name. The cell carries the variable's
declared type, so `{ $_ = 'x' }($int-var)` still dies.

`t/control/block-topic-binds-caller-container.t` pins the identity, write and
type cases, all checked against rakudo.

Still open:

- a mainline block variable that keeps a plain value in its env mirror;
- the pointy parameter's per-call Scalar, part (3) of #17134.
