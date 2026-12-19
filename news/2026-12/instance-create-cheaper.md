# Creating an object costs less

`nqp::create` of a plain class and a bare `Class.new` both got cheaper
(#22816):

- the object is built in its heap node instead of being moved there through
  several stack copies, an object's inline attribute slots are freed by
  visiting only the slots it uses, and its DESTROY test is inline;
- `nqp::create` of the class it created last is answered with one
  comparison (no kind, shape or uninstantiable lookups), and a type-object
  operand's memo is lock-free;
- `Class.new` with no arguments is answered from the call site's
  construction memo, as `Class.new(k => v)` already was.

An `nqp::create` loop went from about 1,800 to 1,290 instructions per object
(155 to 90 ns), a bare `.new` loop from about 4,650 to 3,070 (319 to 268 ns).

A coercion-typed attribute's default (`has Int() $.x = "42"`) was stored
uncoerced (a `Str`) when the construction kernel built the object; it is
coerced again.
