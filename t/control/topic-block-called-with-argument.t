use Test;

# A block that reads its implicit `$_`, called with one argument. Every body is
# called three times, so that a call which reuses what the first one settled is
# checked too.

plan 47;

sub thrice(&block, $argument, $expected, $what) {
    is block($argument), $expected, "$what (call $_)" for 1..3;
}

my $k = 10;
thrice { $_ + 1 }, 4, 5, 'an operator';
thrice { $_ * $k }, 4, 40, 'an outer variable';
thrice { .chars }, 'abc', 3, 'a method of the topic';
thrice { $_ > 3 ?? 'big' !! 'small' }, 4, 'big', 'a ternary';
thrice { $_ ~~ /b/ ?? 'yes' !! 'no' }, 'abc', 'yes', 'a match';
thrice { "<$_>" }, 'x', '<x>', 'an interpolation';
thrice { .[1] }, [7, 8, 9], 8, 'an element of the topic';
thrice { my $y = $_ + 1; $y * 2 }, 4, 10, 'a declared variable';

# The topic of the caller is untouched, and does not reach the block.
{
    my &f = { $_ + 1 };
    my @seen;
    for 10, 20 {
        @seen.push(f(1), $_);
    }
    is @seen, [2, 10, 2, 20], "the caller's topic stays";
}

# Without an argument the topic is the enclosing one.
{
    my &f = { $_ // 'none' };
    is f(5), 5, 'with an argument';
    given 3 {
        my &g = { $_ + 1 };
        is g(), 4, 'without one, the enclosing topic';
        is g(7), 8, 'and with one, the argument';
        is g(), 4, 'and without one again';
    }
}

# A routine called by the block has a topic of its own.
{
    sub own-topic { $_ // 'undefined' }
    my &f = { own-topic() ~ $_ };
    is f('x'), 'undefinedx', "a callee's topic is its own";
    is f('y'), 'undefinedy', 'again';
}

# Blocks inside the block.
{
    my &f = { my $outer = $_; (1, 2).map({ $_ + $outer }).join(',') };
    is f(10), '11,12', 'a block inside a block';
    my &g = { (1, 2).map(-> $v { $v + $_ }).join(',') };
    is g(10), '11,12', 'a pointy block inside reads the topic';
    is g(20), '21,22', 'and the next call its own';
}

# The topic is the variable itself.
{
    my $v = 1;
    my &inc = { $_++ };
    inc($v);
    inc($v);
    is $v, 3, 'a store to the topic reaches the argument';
    my &same = { $_ };
    same($v) = 9;
    is $v, 9, 'the topic as the value is the variable';
}

# Arguments that are not plain values.
{
    my &f = { $_ + 1 };
    is-deeply f(1 | 2), (2 | 3), 'a junction is passed whole';
    my &p = { .value };
    is p((a => 5)), 5, 'a Pair';
    my &t = { .^name };
    is t(Int), 'Int', 'a type object';
    is t(Nil), 'Nil', 'Nil';
}

# A failure inside, and a value returned through the routine around it.
{
    my &f = { die "bad $_" };
    dies-ok { f(3) }, 'an exception leaves the block';
    is (try { f(3) }) // "caught {$!.message}", 'caught bad 3', 'with its message';
    sub leaving($n) { my &f = { return $_ * 2 if $_ > 2; 'small' }; f($n) ~ '!' }
    is leaving(1), 'small!', 'a block that does not return';
}

# Blocks whose argument is not a topic.
{
    my &named = { $^a + 1 };
    is named(4), 5, 'a placeholder block';
    my &none = -> { 7 };
    dies-ok { none(1) }, 'a pointy block without parameters takes none';
    is none(), 7, 'and is called without';
    my &list = { [$_] };
    is-deeply list((1, 2)), [1, 2], 'a list as the topic is not an item';
}
