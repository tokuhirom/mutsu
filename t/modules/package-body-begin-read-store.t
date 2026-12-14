use Test;

# A package or module body's own scalar stays assignable after a BEGIN that
# ran at parse time reached it (#20022). The BEGIN's replay used to bind the
# variable to the bare value the run left in it (a type object or a value),
# so the body's own `$p = 3` died.

plan 9;

package P1 { my $p = 1; BEGIN { my $c = \($p) }; $p = 3; our $r = $p }
is $P1::r, 3, 'a BEGIN capture of a package body scalar';

package P2 { my $p = 1; our $l = BEGIN { $p }; $p = 3; our $r = $p }
is $P2::r, 3, 'a value-form BEGIN read of a package body scalar';
is-deeply $P2::l, Any, 'the BEGIN read the static state';

package P3 { my $p = 1; our @l = BEGIN { [\($p)] }; $p = 3 }
is-deeply @P3::l[0][0], Any, 'a value-form BEGIN capture keeps the static container';

module M4 { my $p = 1; BEGIN { $p }; $p = 3; our $r = $p }
is $M4::r, 3, 'a module body scalar';

package P5 { my $p = 1; BEGIN { $p = 5 }; $p = 3; our $r = $p }
is $P5::r, 3, 'a BEGIN that assigned a package body scalar';

package P6 { my $p; BEGIN { $p = 5 }; our $before = $p; $p = 3; our $r = $p }
is $P6::before, 5, 'the body sees what the BEGIN assigned';
is $P6::r, 3, 'and can assign it again';

package P7 { my Int $t = 1; BEGIN { $t }; $t = 3; our $r = (try { $t = "x"; 1 }) // $t }
is $P7::r, 3, 'a typed package body scalar keeps its type check';
