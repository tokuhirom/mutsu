# Errors about a type name point at the name

`class A { trusts U }`, `class A does R { }`, `sub f(Foo $x) { }`,
`sub f() returns Foo { }` and `my Foo $x` with an undeclared type pointed at
the start of the statement, or at nothing. The `<HERE>` mark, `.line`, `.pre`
and `.post` now say what rakudo says, in a program and in an `EVAL`. A class
that fails to compose (`Method 'm' must be implemented by A ...`) is reported
at its name.

- The `.gist` of an `X::Comp::Group` shows each of its errors with its own
  position.
- `'A' cannot inherit from 'Foo' because it is unknown.` is reported without
  a position, as rakudo does.
- `has Int $.a = X::AdHoc` is refused while it is compiled.
