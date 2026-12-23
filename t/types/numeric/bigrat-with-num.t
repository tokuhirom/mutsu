use Test;

# A rational whose numerator or denominator needs more than 64 bits, together
# with a Num, computes with the Num nearest to it (#23238).

my $n = 0.27639320225002103035908263312687237645593816403885;

is-deeply $n / 1e0, $n.Num, 'Rat / Num';
is-deeply 1e0 / 0.1234567890123456789, 1e0 / 0.1234567890123456789.Num, 'Num / Rat';
is-deeply (2**70) / 3 / 1e0, 3.935305402391371e+20, 'a big numerator';
is-deeply $n.FatRat / 2e0, $n.Num / 2e0, 'FatRat / Num';
is-deeply 2e0 / $n.FatRat, 2e0 / $n.Num, 'Num / FatRat';
is-deeply $n * 1e0, $n.Num, 'Rat * Num';
is-deeply $n + 0e0, $n.Num, 'Rat + Num';
is-deeply $n - 0e0, $n.Num, 'Rat - Num';
is-deeply $n % 1e0, $n.Num % 1e0, 'Rat % Num';
is-deeply $n ** 1e0, $n.Num, 'Rat ** Num';
is-deeply $n / 1i, $n.Num / 1i, 'Rat / Complex';
ok $n == $n.Num, '==';
ok $n == $n.Num + 0i, '== a Complex';
is-deeply $n cmp $n.Num, Same, 'cmp';
is-deeply $n <=> $n.Num, Same, '<=>';
is-deeply $n.Complex, Complex.new($n.Num, 0e0), '.Complex';
is-deeply 0e0 / $n, 0e0, 'a zero numerator';
fails-like { $n / 0e0 }, X::Numeric::DivideByZero, 'a zero Num divisor';

my $wrong = 0;
for ^300 {
    my $q = (10**49 .. 10**50).pick / 10**50;
    $wrong++ unless $q * 1e0 == $q.Num && $q / 1e0 == $q.Num && 1e0 / $q == 1e0 / $q.Num;
}
is $wrong, 0, 'random 50-digit decimals';

done-testing;
