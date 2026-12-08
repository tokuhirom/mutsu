use Test;

# A package or class body's run gets fresh containers for its own `my`
# scalars, as on rakudo: a BEGIN-time capture of one keeps the compile-time
# container, which the body's later assignments do not reach (#20022). The
# unit mainline, by contrast, adopts the captured container (ADR-19885).

plan 5;

package P { my $p = 1; our @l; BEGIN { @l = [\($p)] }; $p = 3 }
is-deeply @P::l[0][0], Any, 'a package body scalar captured at BEGIN time';

class C { my $c = 1; our @m; BEGIN { @m = [\($c)] }; $c = 4; method get { $c } }
is-deeply @C::m[0][0], Any, 'a class body scalar captured at BEGIN time';
is C.get, 4, 'and a method still reads the body run-time container';

package Q { my $q; BEGIN { $q = 2 }; our @l; BEGIN { @l = [\($q)] }; $q = 9 }
is @Q::l[0][0], 2, 'the capture keeps the value the BEGIN gave it';

my $u = 1;
my @ul = BEGIN { [\($u)] };
$u = 5;
is @ul[0][0], 5, 'a mainline scalar still shares its container';
