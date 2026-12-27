use v6;
use Test;

# Rakudo before 2026.12 lost the sign of a negative Int raised to a negative
# odd power (`(-2) ** -3` was 0.125).

plan 7;

is-deeply (-2) ** -3, -0.125, 'a negative base, an odd exponent';
is-deeply (-2) ** -2, 0.25, 'a negative base, an even exponent';
is-deeply (-3) ** -3, -1/27, 'a base that is no power of two';
is-deeply 2 ** -3, 0.125, 'a positive base';
is-deeply (-1) ** -5, -1.0, 'minus one';
my $base = -2;
my $exponent = -3;
is-deeply $base ** $exponent, -0.125, 'operands from variables';
is-deeply ($base, 3).map(* ** $exponent).List, (-0.125, 1/27), 'in a closure';
