use Test;

# Small bodies that only compute on integers, called often enough for every
# lane, with the arguments that have to leave the lane in between.

plan 60;

sub rotl(uint32 $n, $b) { $n +< $b +| $n +> (32 - $b) }
is (rotl(1, $_) for ^4).join(' '), '1 2 4 8', 'a native parameter';
is rotl(0xFFFFFFFF, 4), 0xFFFFFFFF +< 4 +| 0xF, 'its largest value';
is rotl(2**32 + 1, 1), 2, 'one that wraps';
is rotl(-1, 0), 0xFFFFFFFF, 'a negative one wraps too';
is rotl(3, 40), 3 +< 40 +| 3 +< 8, 'a negative shift count';
is rotl(1, 100), 1 +< 100 +| 1 +< 68, 'a result past 64 bits';

sub calc($a, $b) { ($a + $b) * ($a - $b) }
is calc(7, 3), 40, 'plain parameters';
is calc(7.5, 2.5), 50, 'Rats';
isa-ok calc(7.5, 2.5), Rat, 'stay Rats';
is calc(3e0, 1e0), 8e0, 'Nums';
isa-ok calc(3e0, 1), Num, 'stay Nums';
is calc(2**62, 1), 2**124 - 1, 'an overflow';
is calc(2**70, 1), 2**140 - 1, 'a big argument';
is calc('7', '3'), 40, 'strings';
is calc(True, 0), 1, 'a Bool';
is calc(any(1, 2), 1).gist, 'any(0, 3)', 'a Junction';
is calc(<7>, 3), 40, 'an allomorph';
{
    my $x = 9;
    is calc($x, 1), 80, 'a variable';
    is calc($x, $x), 0, 'the same one twice';
    is $x, 9, 'which is untouched';
    my @a = 5, 6;
    is calc(@a[1], @a[0]), 11, 'elements';
    is calc(@a, 1), 3, 'an array counts';
}
dies-ok { EVAL 'calc(1)' }, 'too few arguments';
dies-ok { EVAL 'calc(1, 2, 3)' }, 'too many';

sub dm(Int $a, Int:D $b) { $a div $b * 100 + $a mod $b }
is dm(-7, 2), -399, 'div and mod are floored';
is dm(7, -2), -401, 'for a negative divisor too';
is dm(-7, -2), 299, 'and for two';
dies-ok { my $r = dm(1, 0); $r.Str }, 'a zero divisor';
dies-ok { my $s = 'x'; dm($s, 1) }, 'a parameter is still checked';
dies-ok { my $s = Int; dm(1, $s) }, 'and its :D';

sub pw($a, $b) { $a ** $b }
is pw(3, 4), 81, 'a power';
is pw(2, 63), 2**63, 'a large one';
is pw(2, -1), 0.5, 'a negative exponent';
is pw(-2, 63), -(2**63), 'the smallest integer';

sub neg($a) { -$a }
is neg(5), -5, 'negation';
is neg(-(2**63)), 2**63, 'of the smallest integer';
sub inv($a) { +^$a }
is inv(5), -6, 'bitwise negation';
is inv(2**70), -(2**70) - 1, 'of a big one';
is inv(5.7), -6, 'of a Rat';

sub small(int8 $x) { $x * 2 }
is small(100), 200, 'the body is not in the parameter\'s type';
is small(200), -112, 'the argument is';

my @f = * +^ * +^ *, { $^x +& $^y +| +^$x +& $^z }, (* +| +^*) +^ *, { $^x +^ ($^y +| +^$^z) };
is @f.map({ $_(12, 10, 7) }).join(' '), '1 11 -6 -10', 'code values';
is @f.map({ $_(|(12, 10, 7)) }).join(' '), '1 11 -6 -10', 'with a slip';
is @f.map({ $_(|(12, 10), 7) }).join(' '), '1 11 -6 -10', 'and one beside it';
is @f[0](1, 2, 2**70), 2**70 + 3, 'a big argument';
is @f[0]('1', 2.9, 4), 7, 'arguments to convert';
{
    my @w = 12, 10, 7, 1;
    is @f[1](|@w[0..2]), 11, 'a slipped slice';
    is @f[1](|@w[1..3]), 3, 'another';
    dies-ok { @f[1](|@w) }, 'too many';
}
is (^5).map({ $_ * 3 + 1 }).join(' '), '1 4 7 10 13', 'a topic block';
is (1, 2.5, 3e0, '4').map({ $_ * 2 }).map(*.^name).join(' '), 'Int Rat Num Int', 'over other kinds';
is (reduce -> $a, $b { $a * 10 + $b }, ^6), 12345, 'a reduce';
is ([+] (^30).map({ 2 ** $_ })), 2**30 - 1, 'powers';

sub typed($x --> Str) { $x + 1 }
dies-ok { typed(1) }, 'a return type is checked';
sub outer(--> Int) { my &b = { $^a / 2 }; my &c = { $^a + 1 }; c(b(4).Int) }
is outer(), 3, 'a block in a typed routine';

{
    my $calls = 0;
    sub w($a) { $a + 1 }
    is w(1), 2, 'before a wrap';
    &w.wrap(-> $a { $calls++; callsame() * 10 });
    is w(1), 20, 'and after';
}
{
    multi infix:<+>(Int $a, Int $b where { $a == 41 }) { 'mine' }
    sub plus($a, $b) { $a + $b }
    is plus(41, 1), 'mine', 'a user operator';
    is plus(1, 1), 2, 'which takes no other call';
}
is calc(7, 3), 40, 'still there at the end';
