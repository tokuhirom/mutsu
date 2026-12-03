# A qualified unknown parameter type is rejected at compile time

`sub f(Foo::Nope $x) { }` names no type, and rakudo refuses it at compile time with `Invalid typename 'Foo::Nope' in parameter declaration.`. That includes a name under a loaded module (`use M; sub f(M::Nope $x)`), and inside `EVAL` it is an `X::Parameter::InvalidType`.

mutsu's parameter-type check left every `::`-qualified name alone to avoid false positives, so the program ran (#20015). A qualified name is now rejected when nothing could declare it. It still passes when:

- the registry resolves it (`IO::Path`, `X::AdHoc`, a loaded module's type);
- the unit or a `use`d module's source declares its full name or its last segment (`package Foo { class Bar {} }` makes `Foo::Bar`);
- it is a type-alias constant;
- it starts with a pseudo-package (`CORE::Int`).
