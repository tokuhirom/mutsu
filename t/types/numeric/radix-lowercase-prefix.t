use Test;

# A lowercase 0b/0o/0d/0x in front of the digits of a radix number sets their
# radix; an uppercase letter is one of the digits.

plan 14;

is :16<0xFF>, 255, ':16<0xFF>';
is :8<0o17>, 15, ':8<0o17>';
is :10<0d12>, 12, ':10<0d12>';
is :2<0b11>, 3, ':2<0b11>';
is :8<0xFF>, 255, 'the prefix wins over the radix';
is :16<0b11>, 3, ':16<0b11> is binary';
is :36<0b1>, 1, ':36<0b1> is binary';
is :16<0B1>, 177, 'an uppercase B is a digit';

is :16("0xFF"), 255, ':16("0xFF")';
is :8("0o17"), 15, ':8("0o17")';
is :11("0b11"), 3, 'a string in radix 11 may have a 0b prefix';

is :16<FF>, 255, 'no prefix';
is :16<b1>, 177, 'a digit b without a zero';
throws-like ':2<9>', Exception, 'a digit out of the radix is still refused';
