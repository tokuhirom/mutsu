use Test;

plan 13;

# A list that holds an endless `gather` can still be named in a type error or
# be an element of a set.
{
    my @a = (gather { loop { take $++ } }), 1;
    try { my Int $x = @a };
    is $!.^name, 'X::TypeCheck::Assignment', 'an endless gather in an assigned list';
    sub returns-list(--> Int) { @a }
    try returns-list;
    is $!.^name, 'X::TypeCheck::Return', 'an endless gather in a returned list';
    is set(@a).elems, 2, 'set of a list with an endless gather';
    is (@a (|) (1,)).elems, 2, 'a set operator on a list with an endless gather';
}

# What is read of a gather is a prefix: the rest is there afterwards.
{
    my @g = (gather { take $_ for ^150 }), 1;
    try { my Int $x = @g };
    is @g[0].elems, 150, 'the gather keeps all its elements';
    is @g[0][149], 149, 'the last one too';
}

# An element that cannot be read is an element all the same, and no CATCH sees
# its error.
{
    my @a = 1, 2;
    my @seen;
    sub build(&make) {
        CATCH { default { @seen.push(.message); return 'caught' } }
        make([@a.map({ die 'bad' if $_ == 2; $_ }), 1]);
        'built'
    }
    is build({ set($_) }), 'built', 'set';
    is build({ bag($_) }), 'built', 'bag';
    is build({ $_ (|) (1, 2) }), 'built', 'a set operator';
    is build({ my Promise $p .= new; $p.break($_) }), 'built', 'the reason of a promise';
    is @seen.elems, 0, 'no handler ran';
}

# The reason of a promise is shown whole.
{
    my $p = Promise.new;
    $p.break(((gather { take 'x' for ^300 }), 'z'));
    try await $p;
    is $!.message.chars, 601, 'a long gather in the reason of a promise';
    my $endless = Promise.new;
    $endless.break(((gather { loop { take 1 } }), 'z'));
    is $endless.status, 'Broken', 'an endless one does not hold up the promise';
}
