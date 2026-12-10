use Test;

plan 9;

# A `for` loop's pointy parameters take a `where` post-constraint, as any
# other signature does (Imlib2: `-> Str $key, Int $value where -127 .. 127`).
{
    my @seen;
    for (a => 3, b => -5).map({ .kv }).flat -> Str $key, Int $value where -127 .. 127 {
        @seen.push: "$key=$value";
    }
    is-deeply @seen, ['a=3', 'b=-5'], 'multi-parameter loop, typed and constrained';
}

{
    my @seen;
    for 1, 2, 3 -> $n where * < 10 { @seen.push: $n }
    is-deeply @seen, [1, 2, 3], 'single parameter, WhateverCode constraint';
}

{
    my @seen;
    for 1, 2 -> $n where 1..5 = 3 { @seen.push: $n }
    is-deeply @seen, [1, 2], 'constraint followed by a default';
}

{
    my @seen;
    try { for 1, 7 -> $n where 1..5 { @seen.push: $n } }
    is-deeply @seen, [1], 'the body does not run for a rejected value';
}

throws-like { for 1, 7 -> $n where 1..5 { } }, X::TypeCheck::Binding::Parameter,
    message => /'expected anonymous constraint to be met but got Int (7)'/,
    'a value outside the constraint fails the bind';

throws-like { for 2, 1 -> $n where { $_ > 1 } { } }, X::TypeCheck::Binding::Parameter,
    message => /"parameter '\$n'"/,
    'a block constraint is called with the value';

throws-like { for 1, 2, 3, 400 -> $a, $b where * < 100 { } },
    X::TypeCheck::Binding::Parameter,
    'a later parameter of a multi-parameter loop is checked';

{
    my $ran = 0;
    for <x y> -> $s where .chars == 1 { $ran++ }
    is $ran, 2, 'a topic-method constraint sees the value';
}

{
    my @seen;
    for 1, 2 -> \n where * > 0 { @seen.push: n }
    is-deeply @seen, [1, 2], 'sigilless parameter with a constraint';
}
