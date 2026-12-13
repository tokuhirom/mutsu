# `Metamodel::Primitives.configure_destroy`

`Metamodel::Primitives.configure_destroy($type, $flag)` was missing, so LMDB,
which calls `Metamodel::Primitives.configure_destroy(Txn, 1)` at load time,
failed to load with `No such method 'configure_destroy'` (#21782).

It now works as rakudo's `nqp::settypefinalize` does: a false flag stops the
type's `DESTROY` from running, a true flag turns it back on, and the call
returns the type.
