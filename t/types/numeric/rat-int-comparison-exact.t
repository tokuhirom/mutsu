# `==`, `<`, `<=`, `>`, `>=` on a Rat against an Int or a Rat compare the
# exact values (a cross-multiplication), including parts near the i64 limits
# and negative values; a zero-denominator Rat and NaN keep their answers.
use Test;

plan 28;

my $half = 1/2;
my $zero = 0/7;
ok $zero == 0, 'zero Rat == 0';
ok 0 == $zero, '0 == zero Rat';
nok $half == 0, '1/2 != 0';
ok $half == 0.5, '1/2 == 0.5 (Rat)';
ok 4/2 == 2, '4/2 == 2';
ok -3/4 < 0, 'negative Rat < 0';
ok 0 > -3/4, '0 > negative Rat';
ok 1/3 < 1/2, '1/3 < 1/2';
ok 2/3 > 1/2, '2/3 > 1/2';
ok 1/2 <= 2/4, '1/2 <= 2/4';
ok 1/2 >= 0.5, '1/2 >= 0.5';
nok 1/3 >= 1/2, 'not 1/3 >= 1/2';
nok 5 < 9/2, 'not 5 < 9/2';
ok 4 < 9/2, '4 < 9/2';
ok 9/2 <= 5, '9/2 <= 5';
ok 9/2 >= 4, '9/2 >= 4';

# Parts near the i64 limits must not overflow.
my $big = Rat.new(9223372036854775807, 9223372036854775806);
ok $big > 1, 'large-part Rat > 1';
nok $big == 1, 'large-part Rat != 1';
ok Rat.new(-9223372036854775807, 3) < -3074457345618258602, 'large negative Rat ordering';
ok Rat.new(1, 9223372036854775807) > 0, 'tiny positive Rat > 0';

# Zero denominators and NaN.
ok (1/0) > 5, 'Inf Rat > Int';
ok (-1/0) < 5, '-Inf Rat < Int';
nok (0/0) == 0, 'NaN Rat != 0';
nok NaN < 1, 'NaN < 1 is False';
nok NaN == 1, 'NaN == 1 is False';

# Junctions and Nums still go through the general path.
ok (1/2 | 3) == 3, 'junction of Rat and Int';
ok 1/2 < 0.75e0, 'Rat < Num';
ok 1/2 == 0.5e0, 'Rat == Num';
