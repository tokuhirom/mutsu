# An attribute passed as a named argument binds an `is rw` named parameter

`f(:$!a)` and `f(a => $!a)` into `sub f(:$a! is rw)` now write through to
the attribute, as rakudo does. mutsu used to die with "expects a writable
container". The positional form already worked: the call site marks an
attribute argument as a container candidate, and the VM promotes it when the
callee binds that position by container (ADR-0067). A named argument now
gets the same marker, which the VM gates on whether any named parameter of
the callee is `is rw`/`is raw`, or a `|c` capture forwards it (#20421).
DOM::Tiny's `_parse($html, :$!xml)` was the case found in the ecosystem.
