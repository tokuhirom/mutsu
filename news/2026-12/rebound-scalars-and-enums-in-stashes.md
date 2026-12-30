# A rebound scalar follows its new container, and stashes list enums

`my Int $x = 1; my $z = 2; sub t { $x := $z }; t; $x = "a"` was refused by the
type of `$x`'s declaration, because the bind happened in another scope than the
declaration. A store, `Nil` and an `is rw` argument now go by the type and the
`is default` of the container the variable is bound to (#25692).

`P::.keys` of a package with an `enum E <x y>` lists `E`, `x` and `y` from
a routine too, and `GLOBAL::.keys` lists the root's enums and no longer the
enums of a package (#25676).

`await` of a promise that is kept already, by hand or by a `Supply`, answers
the value without its container, and `.result` keeps the container.

A `state` variable no longer shares its place with a variable of the same name
from an earlier sibling block: `{ my $x = 5; my $c = { $x } }; state $x = 1`
started at 5, and `sub f { { my @x = 5, 6 }; state @x; @x.push(1); @x.elems }`
answered 3 on every call.
