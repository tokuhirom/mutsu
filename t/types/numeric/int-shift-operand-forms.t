use Test;

# `+<` / `+>` take a fast path for two plain Ints (#19686); every other
# operand shape keeps the general coercion and the Str-operand Failure.

plan 14;

is 5 +< 3, 40, 'Int +< Int';
is 40 +> 3, 5, 'Int +> Int';
is -9 +> 1, -5, 'a right shift of a negative Int rounds toward -Inf';
is 5 +< -1, 2, 'a negative left count shifts right';
is 5 +> -2, 20, 'a negative right count shifts left';
is 1 +< 70, 1180591620717411303424, 'a left shift past 64 bits is a BigInt';
is 7 +> 100, 0, 'a right shift past the width is 0';
is -7 +> 100, -1, '... and -1 for a negative Int';
is (2**70) +> 68, 4, 'a BigInt operand shifts';
is 5.9e0 +< 1, 10, 'a Num operand is truncated first';
is "6" +< 1, 12, 'a numeric Str operand numifies';
isa-ok ("abc" +< 1), Failure, 'a non-numeric Str operand is a Failure';
isa-ok (1 +> "x"), Failure, '... as the count too';
{
    sub rotl(uint32 $n, $b) { $n +< $b +| $n +> (32 - $b) }
    is rotl(0x80000001, 1), 0x100000003, 'a native uint32 operand shifts as an Int';
}
