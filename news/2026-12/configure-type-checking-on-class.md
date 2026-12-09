# `configure_type_checking` on a declared class

`Metamodel::Primitives.configure_type_checking` used to accept only a type
built with `Metamodel::Primitives.create_type`. A class declared with `class`
was refused with "first argument must be a custom type". It now takes one, and
type checks honour its configuration:

- the cache: an instance of the class is each type it lists, and
  `:authoritative` makes the list the whole answer;
- `:call_accepts`: a nominal check *against* the class (a typed variable or
  parameter) asks the class's `^accepts_type`.

JSONHound's `Either` makes a parameter typed `Either[Short, Long]` bind any
defined value this way, then lets the parameterized instance decide. Its
`BEGIN` used to fail (REA-only sweep cluster `2813c03b`, #20342).
