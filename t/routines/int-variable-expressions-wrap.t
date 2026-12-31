use Test;

# An expression of `int` variables is `int` arithmetic: it wraps at 64 bits, as
# a whole. An update of a native variable stores only what unboxes to its type.

plan 31;

my int $max = 9223372036854775807;
my int $i = 3;

is $max + $i * $i, -9223372036854775800, 'a product inside a sum';
is $max + $i * 2 - 1, -9223372036854775804, 'a chain of operators';
is $max + $i div 2, -9223372036854775808, 'div inside a sum';
is $max + ($i +& 1), -9223372036854775808, 'a bit operator inside a sum';
{
    my int $s = $max;
    $s = $s + $i * $i;
    is $s, -9223372036854775800, 'stored in an int';
    $s = $max;
    $s += $s * 2;
    is $s, 9223372036854775805, '+= of a product';
}
{
    my $int = 3;
    is $max + $int, 9223372036854775810, 'an Int operand widens';
    is $max + $int * 2, 9223372036854775813, 'and so does a product of one';
    is-deeply $i * $i + 1.5, 10.5, 'a Rat operand';
}

{
    my int $v = 2;
    my int $w = 64;
    is $v ** 64, 0, '** wraps';
    is $v ** $w, 0, '** of two variables';
    is $v ** 63, -9223372036854775808, 'to the lowest int';
    is $i ** 41, -420491770248316829, '3 ** 41';
    is $v ** 10, 1024, 'a small power';
    is $v ** -1, 0, 'a negative exponent answers 0';
    is 2 ** 64, 18446744073709551616, 'literals make an Int';
    is-deeply $v ** 0.5 > 1.41, True, 'a Rat exponent';
    $v **= $w;
    is $v, 0, '**=';
}
{
    my int $v = 10;
    is $v²⁰, 100000000000000000000, 'a superscript exponent widens';
    is-deeply $v⁻², 0.01, 'and may be negative';
}
{
    my int $v = 3;
    my int $t = 0;
    my int $k = 0;
    while $k < 100000 { $t = $t + $v ** 5; $v = $v + $k; $k++ }
    is $t, 4920903556562747248, 'a hot loop wraps';
    sub power(int $x) { $x ** 25 }
    my $sum = 0;
    $sum += power($_) for ^3000;
    my $by-hand = 0;
    for ^3000 -> int $x { my int $r = 1; $r = $r * $x for ^25; $by-hand += $r }
    is $sum, $by-hand, 'a hot sub wraps';
}

# Updates in a sub.
{
    my int $v = 1;
    sub halve { $v /= 2 }
    sub less { $v min= "0" }
    sub more { $v += 1.5 }
    sub add { $v += 2 }
    dies-ok { halve }, 'a Rat does not unbox to an int';
    dies-ok { less }, 'nor does a Str';
    dies-ok { more }, 'nor a sum with a Rat';
    is $v, 1, 'and the variable stays';
    add;
    is $v, 3, 'an int is stored';
}
{
    my num $v = 1e0;
    sub join-one { $v ~= 1 }
    dies-ok { join-one }, 'a Str does not unbox to a num';
    is $v, 1e0, 'and the variable stays';
}
{
    my str $v = "3";
    sub add { $v += 2 }
    dies-ok { add }, 'an Int does not unbox to a str';
    is $v, "3", 'and the variable stays';
}
