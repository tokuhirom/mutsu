use Test;
use nqp;

# #19997: `nqp::push` and `IterationBuffer.push` bind the topic's container,
# as they bind a named variable's (#17957, #17658): a later `$_ = v` shows
# through the buffer. A loop's topic stays each element's own container.
# Expectations are rakudo 2026.11's.

plan 10;

{
    my $k := IterationBuffer.new;
    $_ = 8; nqp::push($k, $_); $_ = 9;
    is-deeply $k.List, (9,), 'nqp::push binds the topic';
}
{
    my $k := IterationBuffer.new;
    $_ = 8; $k.push($_); $_ = 9;
    is-deeply $k.List, (9,), '.push binds the topic';
}
{
    my $k := IterationBuffer.new;
    $_ = 8; $k.unshift($_); $_ = 9;
    is-deeply $k.List, (9,), '.unshift binds the topic';
}
{
    my $k := IterationBuffer.new;
    $_ = 1; nqp::push($k, $_); $_ = 2; nqp::push($k, $_);
    is-deeply $k.List, (2, 2), 'both pushes hold the one topic container';
}
sub in-a-routine {
    my $k := IterationBuffer.new;
    $_ = 8; nqp::push($k, $_); $_ = 9;
    $k.List
}
is-deeply in-a-routine(), (9,), "a routine's topic";

{
    my @a = 1, 2;
    my $k := IterationBuffer.new;
    for @a { nqp::push($k, $_) }
    @a[0] = 5;
    is-deeply $k.List, (5, 2), "a loop's topic is the element's container";
}
{
    my $k := IterationBuffer.new;
    for 1..3 { $k.push($_) }
    is-deeply $k.List, (1, 2, 3), 'each iteration pushes its own topic';
}
{
    my $k := IterationBuffer.new;
    for <a b c> { nqp::push($k, $_) }
    is-deeply $k.List, <a b c>, '... of words too';
}
{
    my $k := IterationBuffer.new;
    given (3, 4) { nqp::push($k, $_) }
    is-deeply $k.List, ((3, 4),), 'a topic bound to a list holds the list itself';
}
is-deeply (map { my $t := IterationBuffer.new; nqp::push($t, $_); $t.List }, 1..2).List,
    ((1,), (2,)), "a map block's topic";
