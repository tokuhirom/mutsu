# A BEGIN in a class body can change its class

`class A { BEGIN A.^add_method("m", method { 7 }) }` gives `A` the method. A
method, attribute, parent or role that a `BEGIN` added in the body of the class
itself was dropped when the declaration was complete. `.^add_trustee` works, and
`.^set_name` on a type from `Metamodel::Primitives.create_type` no longer
overflows the stack.
