use Test;

# `.unique` / `.repeated` compare by `===`; Promises, Channels and Captures.
{
    my @p = Promise.new xx 3;
    is (|@p, |@p).unique.elems, 3, 'Promises';
    is (|@p, @p[1]).repeated.elems, 1, 'a repeated Promise';
    ok (|@p, |@p).unique[1] === @p[1], 'the first of each is kept';
    my @c = Channel.new xx 2;
    is (|@c, |@c, |@p).unique.elems, 5, 'Channels and Promises';
}
{
    is (\(1), \(1), \(2)).unique.elems, 2, 'Captures of values';
    is (\(1, 'a'), \(1, 'a'), \(1, 'b')).unique.elems, 2, 'of two values';
    is (\(1), \('1'), \(1e0), \(1.0)).unique.elems, 4, 'of values of different types';
    is (\(:a(1), :b(2)), \(:b(2), :a(1)), \(:a(1))).unique.elems, 2, 'named parts in any order';
    is (\(), \(), \(1)).unique.elems, 2, 'an empty Capture';
    is (\(1), \(:a(1))).unique.elems, 2, 'positional against named';
    my $x = 1;
    my $y = 1;
    is (\($x), \($y)).unique.elems, 2, 'variables are parts of their own';
    is (\($x), \($x)).unique.elems, 1, 'the same variable';
    is (\($x), \(1)).unique.elems, 2, 'a variable against a value';
    is (\(\(1)), \(\(1)), \(\(2))).unique.elems, 2, 'nested Captures';
    is (\(1), 1, (1,), [1]).unique.elems, 4, 'a Capture against other kinds';
    my $o = Mu.new;
    is (\($o<>), \($o<>), \(Mu.new)).unique.elems, 2, 'objects by identity';
    is (\(any(1, 2)), \(1), \(1)).unique.elems, 2, 'a Junction inside';
}
{
    my @many = (^300).map({ \($_) });
    is @many.unique.elems, 300, 'many Captures';
    is (|@many, |@many).repeated.elems, 300, 'many repeated Captures';
}

done-testing;
