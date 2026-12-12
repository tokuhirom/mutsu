use Test;

plan 8;

# An EVAL whose last statement is an assignment answers the assigned
# variable's value, not whatever `$_` holds (#20797). The values are rakudo's.

my $x;
$_ = 9;
is EVAL(q[$x = 5]), 5, 'a tail scalar assignment is the value';
is $x, 5, 'and it assigns the caller variable';

is EVAL(q[my $q; $q = 7]), 7, 'a tail assignment to the unit own variable';

my @a;
is-deeply EVAL(q[@a = 1, 2]), [1, 2], 'a tail array assignment';

my %h;
is-deeply EVAL(q[%h = a => 1]), {a => 1}, 'a tail hash assignment';

my $n = 1;
is EVAL(q[$n += 5]), 6, 'a tail compound assignment';

my ($c, $v);
BEGIN $c = EVAL q[my $q; $q = 5];
is $c, 5, 'in a parse-time BEGIN';

BEGIN { my $y; $v = EVAL q[$y = 3] }
is $v, 3, 'in a parse-time BEGIN, assigning its lexical';
