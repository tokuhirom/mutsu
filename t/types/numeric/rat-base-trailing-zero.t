use Test;

# https://github.com/tokuhirom/mutsu/issues/23679

plan 8;

is 0.1.base(2), '0.00011', 'a zero left by the rounding is dropped';
is 0.9.base(2), '0.11101', '… also after a carry';
is (-0.1).base(2), '-0.00011', '… of a negative number';
is 0.1.FatRat.base(2), '0.00011', '… of a FatRat';
is (127/128 + 1/1000000).base(2), '0.11111110000000000001', '… after a long fraction';
is 0.1.base(2, 6), '0.000110', 'a number of digits keeps it';
is 0.1.base(3), '0.002201', 'other digits are unchanged';
is 0.5.base(2), '0.1', 'an exact fraction';
