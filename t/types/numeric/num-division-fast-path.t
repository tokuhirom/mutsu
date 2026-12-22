# `/` with a Num operand and a non-zero divisor takes a direct path; every
# other case keeps the general one. Values come from variables so the
# operator runs at run time.
use Test;

plan 12;

my ($one, $three, $two-i, $seven-i, $zero, $nzero, $zero-i) = 1e0, 3e0, 2, 7, 0e0, -0e0, 0;

is $one / $three, 1e0 / 3e0, 'Num / Num';
isa-ok $one / $three, Num, 'Num / Num is a Num';
is $seven-i / 2e0, 3.5e0, 'Int / Num';
is 7e0 / $two-i, 3.5e0, 'Num / Int';
isa-ok $seven-i / 2e0, Num, 'Int / Num is a Num';
ok (NaN / $three).isNaN, 'NaN / Num';
ok (Inf / Inf).isNaN, 'Inf / Inf';
is -$one / $three, -1e0 / 3e0, 'a negative dividend';

throws-like { my $x = $one / $zero; $x.Str }, X::Numeric::DivideByZero,
    'Num / 0e0 still fails';
throws-like { my $x = $one / $nzero; $x.Str }, X::Numeric::DivideByZero,
    'Num / -0e0 still fails';
throws-like { my $x = $one / $zero-i; $x.Str }, X::Numeric::DivideByZero,
    'Num / 0 still fails';

my $acc = 0e0;
$acc = $acc + $_ / 4e0 for ^100;
is $acc, 1237.5e0, 'a warm loop of Int / Num';
