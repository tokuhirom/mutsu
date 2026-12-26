use Test;

# .head(n), .skip(n) and .iterator read the Array when they are read.

plan 21;

{
    my @a = 1, 2;
    my $head = @a.head(5);
    my $skip = @a.skip(1);
    my $rest = @a.skip;
    @a.push(3);
    is $head, (1, 2, 3), '.head(5) has an element that was added later';
    is $skip, (2, 3), '.skip(1) too';
    is $rest, (2, 3), '.skip too';
}
{
    my @a = 1, 2, 3;
    my $head = @a.head(2);
    @a.shift;
    is $head, (2, 3), '.head(2) after a shift';
}
{
    my @a = 1, 2, 3;
    @a = @a.head(2);
    is @a, [1, 2], 'an Array assigned its own .head(2)';
    @a = @a.skip(1);
    is @a, [2], 'an Array assigned its own .skip(1)';
}
{
    my @a = 1, 2, 3, 4;
    $_++ for @a.head(2);
    is @a, [2, 3, 3, 4], 'a loop over .head(2) writes the elements';
    $_++ for @a.skip(2);
    is @a, [2, 3, 4, 5], 'a loop over .skip(2) writes the elements';
    @a.skip(3).map({ $_ = 0 }).sink;
    is @a, [2, 3, 4, 0], '.skip(3).map writes them';
    is @a.skip(1).values.batch(2), ((3, 4), (0,)), '.batch over a window starts at its start';
    is @a.head(3).skip(1).head(1), (3,), 'a chain of windows';
    is @a.head(0).elems, 0, '.head(0) is empty';
    is @a.skip(9).elems, 0, '.skip past the end is empty';
    is @a.head(2).values.rotor(1), ((2,), (3,)), '.rotor over a window ends at its end';
}
{
    my @a = 1, 2, 3;
    my @seen;
    for @a.head(9) { @a.push(9) if @a < 5; @seen.push($_) }
    is @seen, [1, 2, 3, 9, 9], 'a loop over .head(9) sees what its body adds';
}
{
    my @a = 1, 2;
    my $i = @a.iterator;
    @a.push(3);
    is ($i.pull-one, $i.pull-one, $i.pull-one), (1, 2, 3), 'pull-one reads an added element';
    ok $i.pull-one =:= IterationEnd, '... and then ends';
}
{
    my @a = 1, 2;
    my $i = @a.iterator;
    @a.push(3);
    $i.push-all(my @b);
    is @b, [1, 2, 3], 'push-all reads an added element';
    my $j = @a.iterator;
    @a.push(4);
    is List.from-iterator($j), (1, 2, 3, 4), 'List.from-iterator too';
    my $s = Seq.new(@a.iterator);
    @a.push(5);
    is $s, (1, 2, 3, 4, 5), 'Seq.new over the iterator too';
    my \first = @a.iterator.pull-one;
    first = 9;
    is @a[0], 9, 'pull-one hands out the container of the element';
}
