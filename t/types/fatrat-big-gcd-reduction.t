# FatRat and Rat results are reduced by a gcd of big integers (Lehmer's
# algorithm, `value::big_gcd`). These pin reduced results for operands of
# hundreds of digits against rakudo's answers.
use Test;

plan 8;

my $a = FatRat.new(2**400 * 3**50 * 7, 3**40 * 5**90);
my $b = FatRat.new(11**120 + 1, 2**300 * 3**7);
is ($a + $b).nude.map(*.chars).join(','), '220,157', 'sum reduced';
is ($a * $b).denominator % 1_000_000_007, 678442823, 'product reduced';
is ($a - $b).numerator % 998_244_353, 853567764, 'difference reduced';
is ($a / $b).nude.map(* % 1_000_003).join(','), '28559,760535', 'quotient reduced';
is FatRat.new(2**500 * 6, 2**500 * 4).nude.join('/'), '3/2', 'a huge common factor';
is FatRat.new(10**300 + 7, 3).nude.join('/').chars, 303, 'a huge numerator over a small denominator';
my $s = FatRat.new(0, 1);
$s += FatRat.new(1, $_ ** 7) for 1..60;
is "{$s.denominator.chars} {$s.numerator % 1_000_000_007}", '173 501602706', 'a running sum';
is (1/3 + 1/7 * 2**70).^name, 'Rat', 'a Rat stays a Rat';
