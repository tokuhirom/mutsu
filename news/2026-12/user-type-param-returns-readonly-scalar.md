# A user-typed parameter returned bare follows its type's itemization

Since #17094, a plain parameter returned bare is its read-only Scalar when its
nominal type could hold an `Iterable` (`Mu`, `Any`, `Cool`, the `Iterable`
types). The compiler decides that from the type's name, and treated every name
it did not know as non-itemizing. So `-> AnyS $k { $k }(1)` over
`subset AnyS of Any` returned a bare `Int`, and a class doing `Iterable`
returned the bare object. rakudo returns a `Scalar` for both.

A parameter whose type is neither in that table nor a CORE type now returns
through `OpCode::ReadonlyParamCellTyped`, which asks the type registry. A
subset answers for its refinee. A class or role that does `Iterable`, or
inherits an `Iterable` CORE class, itemizes; any other user type keeps the bare
value. CORE-typed parameters compile as before. A routine returning a
user-typed parameter stays on the bytecode path rather than TRIR (#20065).
