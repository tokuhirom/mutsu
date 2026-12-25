use Test;

# `xor`, `orelse`, `andthen`, `notandthen`, `^^`, `min` and `max` associate
# only with themselves: next to another operator of their level the program is
# refused (#24063). This file passes under both mutsu and raku.

my @refused =
    '0 or 3 xor 4', '0 or 3 orelse 4', '0 xor 3 orelse 4',
    '1 and 2 andthen 3', '1 and 2 notandthen 3', '0 || 3 ^^ 4', '0 // 3 ^^ 4',
    '0 || 3 min 4', '0 // 3 max 4', 'my $x = 0 or 3 xor 4';

my @accepted =
    '0 or 0 or 4' => 4,
    '0 xor 3 or 4' => 3,
    '0 xor 0 xor 4' => 4,
    '0 or 3 and 4' => 4,
    '1 andthen 2 andthen 4' => 4,
    '0 || 0 || 4' => 4,
    '0 ^^ 0 ^^ 4' => 4,
    '0 // 3 || 4' => 4,
    '3 min 4 min 5' => 3,
    '0 or (3 xor 0)' => 3;

plan @refused + @accepted;

for @refused -> $code {
    throws-like $code, X::Syntax::NonAssociative, $code;
}
for @accepted -> (:key($code), :$value) {
    is EVAL("($code)"), $value, $code;
}
