use Test;

plan 12;

# Big fraction + - * / reduce on the operands' gcds (#22603); the results
# must be the same lowest-terms fractions as before.
my $a = FatRat.new(2**80 * 3, 5**40 * 7);
my $b = FatRat.new(5**38 * 11, 2**70 * 9);
is ($a + $b).nude.join('/'), FatRat.new($a.numerator * $b.denominator + $b.numerator * $a.denominator, $a.denominator * $b.denominator).nude.join('/'), 'FatRat + FatRat is in lowest terms';
is ($a - $a).nude.join('/'), '0/1', 'x - x is 0/1';
is ($a * $b).nude.join('/'), FatRat.new($a.numerator * $b.numerator, $a.denominator * $b.denominator).nude.join('/'), 'FatRat * FatRat is in lowest terms';
is ($a / $b).nude.join('/'), FatRat.new($a.numerator * $b.denominator, $a.denominator * $b.numerator).nude.join('/'), 'FatRat / FatRat is in lowest terms';
is ($a / -$b).sign, -1, 'dividing by a negative FatRat moves the sign to the numerator';
ok ($a / -$b).denominator > 0, 'and keeps the denominator positive';
is ($a * 0).nude.join('/'), '0/1', 'FatRat times zero is 0/1';
is ($a * 5**40).nude.join('/'), FatRat.new(2**80 * 3, 7).nude.join('/'), 'FatRat times Int cancels the shared factor';
is (FatRat.new(1, 6) + FatRat.new(1, 10)).nude.join('/'), '4/15', 'denominators sharing a factor';
is (FatRat.new(1, 6) + FatRat.new(1, 3)).nude.join('/'), '1/2', 'a sum that cancels into the shared factor';
is ((2**70 / 3**50) + (1 / 3**49)).WHAT.^name, 'Num', 'a Rat sum whose denominator passes 64 bits is still a Num';
is (FatRat.new(1, 3) / FatRat.new(0, 1)).Num, Inf, 'division by zero keeps its answer';
