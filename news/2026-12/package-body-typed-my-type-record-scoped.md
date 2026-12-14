# A package body's typed `my` no longer lends its type to a namesake

When a package body was left, it copied the type record of a typed `my` it
declared (`my Int $p`) out to the enclosing scope, because the record's
internal key contains `::` and was taken for a package-qualified write. A
same-named variable of another package could then fail its stores against
that type: `package A { my $p = 1; our $l = BEGIN { $p } }; package B { my
Int $p = 1; BEGIN { $p } }` died with "Type check failed in assignment to
$p; expected Int". The record now stays with the body that declared the
variable. Fixes #22103.
