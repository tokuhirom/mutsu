# RakuAST lookups resolve enums, imports, package members and outer names

`resolution` and `resolved-value` of a RakuAST lookup now give what Rakudo 2026.12 gives for more
names (#24929):

- the type and the values of an `enum`, a `subset`, and the members of a package (`M::C`, `M::E::a`),
- `$?MODULE`, and `$?CLASS` in a role (a `RakuAST::Type::Capture`),
- `$_`, `$/` and `$!`, each by the scope that declares it, with a `name`,
- a routine that a `use` in the parsed text imports, with the routine as its value,
- the variables, constants, types and subs of the scope that calls `.AST`
  (a `RakuAST::Declaration::External`).

The value of a member of an anonymous enum prints as `::a`, no longer with an internal name.
