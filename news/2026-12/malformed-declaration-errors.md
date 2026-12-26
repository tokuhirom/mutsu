# Declarations that cannot be read are refused as in rakudo

`my ($a, $!x)`, `has $.0`, `has ($.a, $!0)`, `my foo(3)` and
`grammar is Int { }` were accepted. They are compile-time errors now.

These had a general parse error and now have the one of the construct:

- `class does R { }`, `role A B { }`: "Unable to parse class definition"
- `constant X = ;`: "Malformed initializer", and "Malformed binding" for `:=`
- `my Int;`: "Malformed my (did you forget a variable after type?)"
- `my foo 3`: "Type 'foo' is not declared" and "Malformed my"
- `has 3`, `has $`: "Malformed has" and "Cannot declare an anonymous 'has'
  scoped variable"

The clauses of a grammar's header may come in any order (`grammar G does R is
rw { }`), and `hides`, `is DEPRECATED` and `is repr` work there.
