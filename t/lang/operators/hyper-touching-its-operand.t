use v6;
use Test;

# A `»` that touches its operand starts a hyper postfix: an infix hyper
# operator needs whitespace before it, and a method call needs its dot.

my @refused =
    '@a»+»1'            => 'Malformed postfix',
    '@a>>+>>1'          => 'Malformed postfix',
    '@a»+«@a'           => 'Malformed postfix',
    '@a»+=»1'           => 'Malformed postfix',
    '@a»-»1'            => 'Malformed postfix',
    '@a»!==»1'          => 'Malformed postfix',
    '@a»=>»1'           => 'Malformed postfix',
    '(1, 2)»~»"a"'      => 'Malformed postfix',
    '@a.list»*»2'       => 'Malformed postfix',
    '@a[0, 1]»*»2'      => 'Malformed postfix',
    '5»+»1'             => 'Malformed postfix',
    '@a»&abs'           => 'Malformed postfix',
    '@a»abs'            => 'Missing dot on method call',
    '@a>>abs'           => 'Missing dot on method call',
    '@a»max»1'          => 'Missing dot on method call';

plan @refused + 9;

for @refused -> (:key($code), :value($message)) {
    throws-like 'my @a = 1, 2; ' ~ $code, X::Syntax, :message(/$message/), "$code is refused";
}

my @a = 1, 2;
my @n = [1, 2], [3, 4];
is-deeply (@a »+» 1), [2, 3], 'whitespace on both sides';
is-deeply (@a »+»1), [2, 3], 'whitespace before the operator is enough';
is-deeply @a».succ, [2, 3], 'a method';
is-deeply @a>>.succ, [2, 3], 'a method, ASCII';
is-deeply @a»², [1, 4], 'a power';
is-deeply @a»i, [1i, 2i], 'the wordy postfix operator';
is-deeply @n»[0], (1, 3), 'a subscript';
@a»++;
is-deeply @a, [2, 3], 'an increment';
sub postfix:<¡>($x) { $x * 10 }
is-deeply @a»¡, [20, 30], 'a declared postfix operator';
