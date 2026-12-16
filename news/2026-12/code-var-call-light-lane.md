# A call through a `&code` binding to a plain routine takes the light call path

A call such as `h($x)` after `my &h = &g`, or `cb($v)` inside `sub apply(&cb, $v)`, used to go
through the general value-call chain on every call. That chain drained the arguments into a
vector, decoded the call site's argument sources, and probed the target for multi
dispatchers, wrappers, CALL-ME roles and other shapes before it reached the same positional
light call that a direct `g($x)` uses.

When the `&h` slot or captured `&h` holds a plain program-scope routine that the light call
already accepts, the call now binds the arguments straight from the stack. A multi, a wrapped
routine, a closure, a call in lvalue context, and arguments the light bind does not take
still go through the general path (#9912).
