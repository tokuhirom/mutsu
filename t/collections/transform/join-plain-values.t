use Test;

plan 5;

# `join` over strings and integers, bare and in containers.
is (1, 'a', 2).join('-'), '1-a-2', 'Int and Str';
my @a = -7, 'e0+', 12;
is @a.join, '-7e0+12', 'array elements';
is (1, 2.5, 'x').join(','), '1,2.5,x', 'a Rat among them';
is ('e', "\x[301]", 1).join, "\x[e9]1", 'the result is in NFC';
is (1, any('a', 'b')).join('') eq '1a', True, 'a junction still threads';
