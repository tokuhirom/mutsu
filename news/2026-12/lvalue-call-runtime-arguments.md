# Name write-through call arguments after evaluation

The VM and runtime builtins now read method, named routine, callable, and
index write-through calls through one typed argument view. Their positional
layouts and the caller-variable writeback positions live in `lvalue_call`,
beside the constructors and compile-time reader. This keeps future changes to
a write-through form from silently shifting an index at one runtime consumer.
