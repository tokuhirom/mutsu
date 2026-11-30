use Test;
use nqp;

plan 10;

my $capture = \(1);
my $associative = Associative;
my $positional = Positional;

is nqp::istype($capture, $associative), 0, 'Capture is not an Associative through a variable type';
is nqp::istype($capture, Associative), 0, 'Capture is not an Associative through a literal type';
nok $capture ~~ Associative, 'Capture does not smartmatch Associative';
is nqp::istype($capture, $positional), 0, 'Capture is not a Positional';
nok $capture ~~ Positional, 'Capture does not smartmatch Positional';
nok Capture ~~ Associative, 'Capture type object is not Associative';
nok Capture ~~ Positional, 'Capture type object is not Positional';
ok %(x => 1) ~~ Associative, 'Hash remains Associative';
ok (x => 1) ~~ Associative, 'Pair remains Associative';
ok [1] ~~ Positional, 'Array remains Positional';
