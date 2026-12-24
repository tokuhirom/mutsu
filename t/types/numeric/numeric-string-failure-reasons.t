use Test;

# #23511: a string that is no number says where it stops being one, and .Int
# refuses the same strings as .Numeric.

my @refused =
    '0b1_',     3, 'trailing characters after number',
    '1_',       1, 'trailing characters after number',
    '1__2',     1, 'trailing characters after number',
    '1.5_',     3, 'trailing characters after number',
    '1e5_',     3, 'trailing characters after number',
    '1.5.5',    3, 'trailing characters after number',
    '0x1__2',   3, 'trailing characters after number',
    '1/2x',     3, 'trailing characters after number',
    ':3<1>x',   5, 'trailing characters after number',
    '_1',       0, "base-10 number must begin with valid digits or '.'",
    '-',        1, "base-10 number must begin with valid digits or '.'",
    '0b',       2, "base-2 number must begin with valid digits or '.'",
    '0b-1',     2, "base-2 number must begin with valid digits or '.'",
    '0o8',      2, "base-8 number must begin with valid digits or '.'",
    '+0xg',     3, "base-16 number must begin with valid digits or '.'",
    ':3<>',     3, "base-3 number must begin with valid digits or '.'",
    '1.',       2, 'radix point must be followed by one or more valid digits',
    '0x1.g',    4, 'radix point must be followed by one or more valid digits',
    '1ex',      2, "'E' or 'e' must be followed by decimal (base-10) integer",
    '1/',       2, "denominator expected after '/'",
    '1+2',      3, "imaginary part of complex number must be followed by 'i' or '\\i'",
    '1*2',      3, "'*' multiplier base must be followed by '**' and exponent",
    ':x',       1, "radix (in decimal) expected after ':'",
    ':3x',      2, "malformed ':3' style radix number, expecting '<' or '[' after the base",
    ':3<1__2>', 4, "malformed ':3' style radix number, expecting '>' after the body",
    ':3<13>',   4, "malformed ':3' style radix number, expecting '>' after the body",
    ':3<1 >',   4, "malformed ':3' style radix number, expecting '>' after the body",
    ':37<1>',   4, 'Cannot convert radix of 37 (max 36)';

plan 2 * @refused / 3 + 8;

for @refused -> $text, $pos, $reason {
    throws-like { $text.Int.sink }, X::Str::Numeric, "'$text'.Int",
        :$pos, :$reason, source => $text;
    throws-like { $text.Numeric.sink }, X::Str::Numeric, "'$text'.Numeric", :$pos;
}

is-deeply '1_000'.Int, 1000, 'single underscores are fine';
is-deeply '0x_1F'.Int, 31, '... also after a prefix';
is-deeply ':16<F.8>'.Int, 15, 'the .Int of a fraction';
is-deeply '0x1/2'.Numeric, 0.5, 'a numerator in base 16';
is-deeply '1/0x2'.Numeric, 0.5, 'a denominator in base 16';
is-deeply ':3<12>/2'.Numeric, 2.5, 'a numerator in base 3';
is-deeply '0b11/0x2'.Int, 1, '.Int of a radix fraction';
is-deeply '12345678901234567890123'.Int, 12345678901234567890123, 'a big integer';
