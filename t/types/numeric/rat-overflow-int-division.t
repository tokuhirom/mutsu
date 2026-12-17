use Test;

# `Int / Int` makes a Rat itself, so `$*RAT-OVERFLOW = FatRat` applies to it
# too: `1 / 10 ** 405` has a denominator past 64 bits and is a FatRat, not
# the Num (0e0) mutsu returned (#22466; Raku++'s pi.raku benchmark kernel
# printed wrong digits after ~320 because its epsilon became 0).
#
# Every divisor is computed at run time: rakudo constant-folds `1 / 2**70`
# at compile time, before the mainline assigns the dynamic.

plan 7;

sub big(Int $e) { 10 ** $e }

my $n = 405;
is (1 / big($n)).WHAT, Num, 'by default an overflowing Int / Int degrades to Num';

$*RAT-OVERFLOW = FatRat;

my $eps = 1 / big($n);
is $eps.WHAT, FatRat, 'with $*RAT-OVERFLOW = FatRat, Int / BigInt is a FatRat';
ok $eps > 0, 'and keeps its value (not 0)';
is $eps * big($n), 1, 'exactly';
is (big($n) / big($n + 1)).WHAT, Rat, 'a quotient that reduces into range stays a Rat';
is (7 / big(30)).WHAT, FatRat, 'a BigInt divisor past 64 bits after reduction is a FatRat';
is (1 / 3).WHAT, Rat, 'ordinary Int / Int is unaffected';
