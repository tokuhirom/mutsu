# Assigning to a built-in `rw` method goes through lvalue rows

`$handle.nl-out = "!"`, `$handle.chomp = False`, `$failure.handled = True` and
their kin were by-name arms in the method-assignment path, with separate arms
for a native handle and a user `IO::Handle` subclass. They are now **lvalue
rows**: `(owner, name, store)` entries found along the receiver's MRO, one store
per method, so a subclass reaches `IO::Handle`'s rows the way it reaches its
methods. Behaviour is unchanged (ADR-11276 §9.239).
