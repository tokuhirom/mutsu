# `use lib` with an undefined argument is `X::LibEmpty`

`use lib`'s argument is evaluated at BEGIN time, before the unit's variables hold anything. So `my $d = "x"; use lib $d` names an undefined value, and rakudo refuses it as an empty repository specification: `Repository specification can not be an empty string.  Did you mean 'use lib "."' ?` (`X::LibEmpty`).

mutsu evaluated the argument at BEGIN time too, but turned the undefined value into the path `(Any)` and registered it, so the program ran (#20016). An undefined spec is now the empty string a type object's `Str` is, and fails the same way, with rakudo's message. A value that BEGIN time does see (a `constant`, a variable a `BEGIN` block assigned) works as before.
