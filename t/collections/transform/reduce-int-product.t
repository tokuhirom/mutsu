use v6;
use Test;

# `[*]` and `.reduce(&[*])` over plain Ints multiply as a balanced product
# (#23242). The answer and every rule of infix `*` stay those of the left fold.

plan 24;

sub fold(@n) { my $p = 1; $p = $p * $_ for @n; $p }

is ([*] 1..25), 15511210043330985984000000, '25!';
is ([*] 1..3000), fold(1..3000), '[*] of a long range is the left fold';
is (1..3000).reduce(&[*]), fold(1..3000), '.reduce(&[*]) agrees';
is (1..3000).reduce(&infix:<*>), fold(1..3000), '&infix:<*> spelling';
is ([×] 1..30), fold(1..30), '[×] is the same operator';

my @mixed = (-7, 2**70, 3, -(2**64), 9223372036854775807, -9223372036854775808, -1);
is ([*] @mixed), fold(@mixed), 'big, negative and extreme factors';
is ([*] @mixed.reverse), fold(@mixed), 'in any order';
is ([*] |@mixed, 0), 0, 'a zero factor';
is ([*] -9223372036854775808, 1).WHAT, Int, 'the smallest machine Int';
is ([*] -9223372036854775808, -1), 9223372036854775808, 'and its negation';

is ([*] ()), 1, 'no factors';
is ([*] 5), 5, 'one factor';
is ([*] "3", 4), 12, 'a Str factor is numified';
isa-ok ([*] 2, 1/2, 4), Rat, 'a Rat factor keeps its type';
isa-ok ([*] 2**70, 1e0), Num, 'a Num factor keeps its type';
is ([*] True, 5, True), 5, 'Bool factors';
is ([*] 1|2, 3), 3|6, 'a Junction factor threads';

my ($x, $y) = 2**40, 2**41;
is ([*] $x, $y), 2**81, 'factors in variables';
my @a = 1..5;
is ([\*] @a), (1, 2, 6, 24, 120), '[\*] keeps every partial product';
is ([R*] 2..30), fold(2..30), '[R*]';

{
    my class V { has $.n }
    multi sub infix:<*>(V $a, V $b) { V.new(n => $a.n + $b.n) }
    is ([*] V.new(n => 1), V.new(n => 2), V.new(n => 3)).n, 6, 'a user candidate is called';
    is ([*] 1..30), fold(1..30), 'and Ints beside it still multiply';
}
{
    my sub infix:<*>($a, $b) { "($a.$b)" }
    is (1, 2, 3).reduce(&[*]), '((1.2).3)', 'a lexical infix:<*> is called, folding left';
}
{
    my $calls = 0;
    is (1..30).reduce({ $calls++; $^a * $^b }), fold(1..30), 'a block still runs per step';
}
