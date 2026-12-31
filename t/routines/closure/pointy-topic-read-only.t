use Test;

# `-> $_` of `with`, `if` and `else` is a read-only parameter, as that of
# `given`, and the outer `$_` is back after the block.

plan 19;

for 'with' => { with $^a -> $_ { ($_, my $q) = 8, 9 } },
    'if'   => { if $^a -> $_ { ($_, my $q) = 8, 9 } },
    'elsif' => { if 0 { } elsif $^a -> $_ { ($_, my $q) = 8, 9 } },
    'given' => { given $^a -> $_ { ($_, my $q) = 8, 9 } }
{
    my @a = 1, 2;
    try .value.(@a[0]);
    is-deeply @a, [1, 2], .key ~ ': a list assignment leaves the source alone';
}
{
    my @a = 1, 2;
    try { with @a[0] -> $_ { ($_, my $q) = 8, 9 } }
    is-deeply @a, [1, 2], 'with on an element';
    with @a[0] <-> $_ { $_ = 8 }
    is-deeply @a, [8, 2], 'with <-> $_ writes';
    with @a[0] { ($_, my $q) = 9, 9 }
    is-deeply @a, [9, 2], 'the topic of a plain block writes';
    with @a[0] -> $_ is copy { $_ = 1 }
    is-deeply @a, [9, 2], 'is copy leaves the source alone';
    if @a[0] <-> $_ { $_ = 7 }
    is-deeply @a, [7, 2], 'if <-> $_ writes';
}
{
    $_ = 5;
    given 3 -> $_ { is $_, 3, 'the topic of given' }
    is $_, 5, 'the outer topic after given';
    with 3 -> $_ { is $_, 3, 'the topic of with' }
    is $_, 5, 'the outer topic after with';
    if 0 { } else -> $_ { is $_, 0, 'the topic of else' }
    is $_, 5, 'the outer topic after else';
}
{
    my @a = 'a', 'b';
    for @a { if 8 -> $_ { }; .=succ }
    is-deeply @a, ['b', 'c'], 'a loop after a pointy topic writes its own elements';
    sub f($_) { given 3 -> $_ { }; $_ }
    is f(7), 7, 'inside a sub with a parameter $_';
    my $s = 'ab';
    with $s -> $_ { dies-ok { s/a/x/ }, 's/// is refused' }
    is $s, 'ab', 'and leaves the source alone';
}
