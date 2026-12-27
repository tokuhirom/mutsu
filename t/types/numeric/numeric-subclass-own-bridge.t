use v6;
use Test;

# An operator of a subclass of Num or Int with a `Bridge` of its own computes
# with what that answers, where rakudo's candidate takes the operands as Real.

plan 17;

my class N is Num { method Bridge { 99e0 } }
my $n = N.new(1.5);
is $n + 1, 100, 'Num subclass + Int';
is $n * 2, 198, 'Num subclass * Int';
is $n ** 2, 9801, 'Num subclass ** Int';
is $n + 1e0, 2.5, 'Num subclass + Num computes with the number';
is $n < 2, False, 'Num subclass < Int';
is $n == 1.5, False, 'Num subclass == Rat';
is $n <=> 2, More, 'Num subclass <=> Int';

my class I is Int { method Bridge { 3e0 } }
my $i = I.new(2);
is $i + 1, 3, 'Int subclass + Int computes with the number';
is $i + 1e0, 4, 'Int subclass + Num';
is 1e0 * $i, 3, 'Num * Int subclass';
is 2e0 ** $i, 8, 'Num ** Int subclass';
is $i ** 2, 4, 'Int subclass ** Int';
is 2.5 + $i, 4.5, 'Rat + Int subclass';

my class A is Rat { method Bridge { 9e0 } }
my $a = A.new(1, 2);
is $a + 1, 1.5, 'Rat subclass + Int';
is $a + 1e0, 10, 'Rat subclass + Num';

my class R does Real { method Bridge { 7e0 } }
is R.new + 1, 8, 'a Real + Int';
is R.new < 8, True, 'a Real < Int';
