# A class body's `my` survives a nested scope's variable of the same name

`class C { my $q = 3; { my $q = 5 }; method m { $q } }` left 5 in the body's
`$q`: a block, branch or loop that is a statement of a class, role or grammar
body wrote its own `my` over the body's. It is now a variable of its own, and
the body's routines keep reading the body's when they are called from there.

In a module or class body, `my $q = 3; { our $q = 5 }` no longer makes the
routines of the package read the package variable instead of the `my`.

Two packages of one file that each declare `our $q` keep their variables apart
when a block in the first one ends, and `{ my $q = 3; { my $q = 5 }; say $q }`
prints 3 also when the file declares `our $q` further down.
