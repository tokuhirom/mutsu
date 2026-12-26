use lib 't/lib';
use Test;
use LocalizedModifiers;

# A localized keyword is as long as it is written, not as long as the English
# one: `с` (two bytes) stands for `with` (four).

plan 4;

my $n = 0;
$n++ ако 1;
is $n, 1, 'a modifier longer than its English word';
$n++ ако 0;
is $n, 1, '... with a false condition';
$n = $n + $_ за 1, 2;
is $n, 4, 'a two-letter `for`';
$n++ с 5;
is $n, 5, 'a one-letter `with`';
