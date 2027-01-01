use Test;

# `abs` of a native variable or of native arithmetic is a native integer, and
# `+` wraps. `abs` of an element, a bound name or another `abs` is an Int.

plan 8;

my int $i = 9223372036854775807;
my int $one = 1;
my int @a = $i;
my \bound := $i;

is abs($i) + abs($i), -2, 'a variable: wraps';
is abs($i) + $one, -9223372036854775808, '... beside a variable';
is abs(-$i) + $one, -9223372036854775808, 'arithmetic: wraps';
is abs(bound) + abs(bound), 18446744073709551614, 'a bound name: an Int';
is abs(bound) + $one, 9223372036854775808, '... beside a variable';
is abs(@a[0]) + $one, 9223372036854775808, 'an element: an Int';
is abs(abs($i)) + $one, 9223372036854775808, 'abs of abs: an Int';
is bound + $one, -9223372036854775808, 'the bound name itself is native';
