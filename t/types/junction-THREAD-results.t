use Test;

# `Junction.THREAD(&code)` answers a junction of the receiver's kind holding
# the code's result for each eigenstate (#20686).

plan 8;

my $j = any(1, 2);
is $j.THREAD(*.so).^name, 'Junction', 'the result is a Junction';
is $j.THREAD({ $_ * 2 }).raku, 'any(2, 4)', 'one result per eigenstate';
is all(1, 2).THREAD({ $_ + 1 }).raku, 'all(2, 3)', 'all keeps its kind';
is one(1, 2).THREAD({ $_ + 1 }).raku, 'one(2, 3)', 'one keeps its kind';
is none(1, 2).THREAD({ $_ + 1 }).raku, 'none(2, 3)', 'none keeps its kind';

my @seen;
any(3, 4).THREAD({ @seen.push($_) });
is-deeply @seen, [3, 4], 'the code runs once per eigenstate, in order';

# A `when` ends that eigenstate's call only; its value is the result.
is any(1, 2, 3).THREAD({ when 2 { 'two' }; $_ }).raku, 'any(1, "two", 3)',
    'a succeeding when gives its value and the others still run';
is any(1, all(2, 3)).THREAD({ $_ + 10 }).raku, 'any(11, all(12, 13))',
    'a nested junction eigenstate autothreads the code';
