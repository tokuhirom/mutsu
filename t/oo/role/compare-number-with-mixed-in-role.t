use v6;
use Test;

# A number with a role mixed in is ordered as its number beside a number, and
# as its string beside a string (#25400).

plan 11;

my $num = 5e0 but True;
is (2**70, $num).max, 2**70, 'a big Int and a Num with a role: .max';
is ($num, 2**70).min, 5, '.min';
is (10, 9e0 but True).max, 10, 'a small Int';
is (10, 9e0 but True, 2**70, 3).sort.join(' '), "3 9 10 {2**70}", '.sort';
is (10, 9e0 but True).minmax.max, 10, '.minmax';
is (2.5 but True, 10).max, 10, 'a Rat with a role';

my $named = 10 but 'x';
is ('a' cmp $named), Less, 'beside a string the mixed-in string counts';
is ($named cmp 'a'), More, 'on either side';
is ('a' max $named), 'x', '`max`';
is ('z', $named).max, 'z', '.max';
is ($named cmp 9), More, 'beside a number the number counts';
