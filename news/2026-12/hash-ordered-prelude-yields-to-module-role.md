# The built-in `Hash::Ordered` yields to the distribution's role

mutsu declares rakudo's core `Hash::Ordered` class from a source prelude in
any compunit that names it, unless the compunit loads the zef distribution
`Hash::Ordered` itself. Two holes made TOP's modules die with "Redeclaration of
symbol 'Hash::Ordered'":

- The source gates read `use Hash::Ordered` with exactly one space, so
  `use<TAB>Hash::Ordered` went unseen. A space in a gate's needle now stands
  for any run of whitespace.
- A module that reaches the distribution's role through another module
  (`use TOP;` then `my %h is Hash::Ordered`) got the prelude class declared
  over that role. The prelude class now yields to a role of that name a loaded
  module already declared, as rakudo's GLOBAL role shadows its setting class.

TOP's `Database::Storage`, `Database::Storage::Memory` and the
`TOP::FieldMode` modules now load (#22455).
