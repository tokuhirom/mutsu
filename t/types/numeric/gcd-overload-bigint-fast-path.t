use Test;

plan 7;

multi infix:<gcd>(Rat:D $a, Rat:D $b) { 777 }

my $result;
for ^50 { $result = (2**90 - 1) gcd (2**85 - 1) }
is $result, 31,
    'an integer call stays with the core candidate after repeated dispatch';
is (1/2) gcd (1/4), 777, 'a matching Rat overload still runs';
is (-(2**120)) gcd (2**100), 2**100, 'mixed signs within u128';
is (2**127) gcd (2**127), 2**127, 'u128 boundary';
is 0 gcd (-(2**127)), 2**127, 'zero and a negative BigInt';
is (2**130 - 1) gcd (2**65 - 1), 2**65 - 1,
    'operands outside u128 keep arbitrary precision';
is (-(2**130)) gcd (2**100), 2**100,
    'negative operands outside u128 keep arbitrary precision';
