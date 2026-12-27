use Test;

# An INIT or CHECK term that answers a variable is the variable, read where the
# term stands (#24992).

plan 6;

my $scalar = 42;
my $init = INIT $scalar;
is $init, 42, 'INIT $var has the value of the variable at the assignment';

my $second = INIT { $scalar };
is $second, 42, 'so does INIT { $var }';

my $check = CHECK $scalar;
is $check, 42, 'and CHECK $var';

my $x = 1;
my $y := INIT $x;
$y = 5;
is $x, 5, 'a bound INIT term is the container';

my $early = INIT { $scalar // "unset" };
is $early, "unset", 'an INIT block that computes ran early';

$scalar = 5;
is $init, 42, 'the assigned value was copied';
