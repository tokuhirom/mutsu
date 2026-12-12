use Test;

# `Num.base` reads the fraction digit by digit in floating point, as rakudo's
# `Real.base` does: a power-of-two radix renders the exact binary value, and
# with no digit count at most `1e8.log($radix)` digits are produced.

plan 14;

is log(2).base(16, 14), '0.B17217F7D1CF78', 'radix 16 renders the exact double';
is log(2).base(16, 20), '0.B17217F7D1CF78000000', 'and pads with zeros once the bits run out';
is (log(2) * 2).base(16, 14), '1.62E42FEFA39EF0', 'with an integer part';
is 0.1e0.base(10, 20), '0.10000000000000000000', 'radix 10 stops where the double reads 0.1';
is pi.base(10), '3.14159265', 'no digit count: eight decimal digits';
is pi.base(2), '11.00100100001111110110101010', 'no digit count: 26 binary digits';
is 0.1e0.base(10), '0.1', 'no digit count stops when the fraction runs out';
is 255.5e0.base(16), 'FF.8', 'a short fraction';
is 1e20.base(16), '56BC75E2D63100000', 'an integer part past 64 bits';
is (-2.75e0).base(2), '-10.11', 'a negative number';
is (-0.25e0).base(10, 1), '-0.3', 'a negative fraction rounds half up';
is 0.999999999e0.base(10, 3), '1.000', 'rounding carries into the integer part';
is 2.5e0.base(10, 0), '3', 'no fraction digits rounds the integer part';
is (2e0 ** -1074).base(16, 14), '0.00000000000000', 'a subnormal';
