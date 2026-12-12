use Test;

# A `UInt` / `UInt:D` multi candidate is chosen for a non-negative Int (or a
# Bool) without running core UInt's `where`, and still refused for a negative
# one. The winner is never cached per argument type: a negative Int seen first
# must not hide the UInt candidate from a later non-negative one.

plan 8;

multi m(UInt:D $k, Numeric:D $x) { "uint:$k" }
multi m(Int:D $k, Numeric:D $x)  { "int:$k" }

my @got = (^5).map({ m($_, 0.5e0) });
is @got.join(','), 'uint:0,uint:1,uint:2,uint:3,uint:4', 'non-negative Int picks UInt:D';
my $neg = -3;
is m($neg, 1), 'int:-3', 'negative Int falls through to Int:D';
is m(7, 1), 'uint:7', 'a later non-negative Int still picks UInt:D';
is m(True, 1), 'uint:True', 'Bool is a UInt';
my $big = 2**70;
is m($big, 1), "uint:$big", 'a big non-negative Int is a UInt';
my $bigneg = -(2**70);
is m($bigneg, 1), "int:$bigneg", 'a big negative Int is not';

multi u(UInt $k) { 'uint' }
multi u(Int:D $k) { 'other' }
multi u($k)      { 'other' }
is u(Int), 'uint', 'smiley-less UInt accepts the Int type object';
my $m1 = -1;
is u($m1), 'other', 'smiley-less UInt rejects -1';

