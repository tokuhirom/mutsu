use Test;

# The items of a sorted or repeated list can be written as in rakudo
# (issue #23183): a sort without a key hands out the array's own containers, a
# sort by a key hands out writable copies.

{
    my @a = 3, 1, 2;
    .++ for @a.sort({ $^b <=> $^a });
    is-deeply @a, [4, 2, 3], 'a two-parameter block: the array is written';
}
{
    my @a = 3, 1, 2;
    .++ for @a.sort(-> $x, $y { $x <=> $y });
    is-deeply @a, [4, 2, 3], 'a two-parameter pointy block';
}
{
    my @a = 2, 1;
    .++ for sort { $^a <=> $^b }, @a;
    is-deeply @a, [3, 2], 'the sub form';
}
{
    my @a = 3, 1, 2;
    my $s = @a.sort({ $^b <=> $^a });
    $s[0]++;
    is-deeply @a, [4, 1, 2], 'an item of a stored sort';
}
{
    my @a = 2, 1;
    $_ = 5 for @a.sort({ $^a.Str cmp $^b.Str }).head(1);
    is-deeply @a, [2, 5], 'a further method keeps the containers';
}
{
    my @a = 3, 1, 2;
    my @seen;
    for @a.sort(-*) { $_++; @seen.push($_) }
    is-deeply @seen, [4, 3, 2], 'a sort by a key: the item can be written';
    is-deeply @a, [3, 1, 2], '... and is a copy';
}
{
    my @a = <B a>;
    my @seen;
    for sort *.lc, @a -> $x is rw { $x ~= '!'; @seen.push($x) }
    is-deeply @seen, ['a!', 'B!'], 'the sub form by a key, with an `is rw` parameter';
    is-deeply @a.join(' '), 'B a', '... is a copy';
}
{
    my @a = 1, 1, 2;
    .++ for @a.repeated;
    is-deeply @a, [1, 2, 2], '.repeated hands out the containers';
}
{
    my @a = 3, 1, 2;
    is @a.sort({ $^b <=> $^a }).join, '321', 'reading a sorted array';
    my @b = @a.sort({ $^b <=> $^a });
    @a[0] = 0;
    is-deeply @b, [3, 2, 1], 'an array filled from a sort is independent';
}

done-testing;
