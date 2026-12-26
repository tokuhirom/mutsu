# An enum value whose name is already declared is reported

`enum L <a b>; enum M <b c>` silently replaced `b`. It now prints rakudo's
worry "Redeclaration of symbol 'b'.", which `no worries` silences and
`use fatal` turns into an error. A `constant` or a sigilless variable of the
same name in the same scope is refused, whichever comes first.
