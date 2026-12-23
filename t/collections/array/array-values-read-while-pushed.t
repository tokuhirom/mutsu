use Test;

# The elements of an Array are read one at a time: one that is pushed while a
# Seq over them is being read is reached (#23332).

plan 17;

{
    my @a = 1, 2, 3;
    my $s = @a.values;
    is $s[0], 1, 'a first element of .values';
    @a.push(4);
    is-deeply $s.List, (1, 2, 3, 4), '... and then a pushed one';
}
{
    my @a = 1, 2, 3;
    my $s = @a.pairs;
    is $s[0].value, 1, '.pairs';
    @a.push(4);
    is $s.elems, 4, '... too';
}
{
    my @a = 1, 2, 3;
    my $s = @a.values;
    is $s[0], 1, 'an assigned array';
    @a = 7, 8;
    is-deeply $s.List, (1, 2, 3), '... leaves the reader its old elements';
}
{
    my @a = 1, 2, 3;
    is-deeply @a.values.map({ @a.push(4) if $_ == 1; $_ }).List, (1, 2, 3, 4),
        'a .map callback pushes';
    @a = 1, 2, 3;
    is-deeply @a.values.grep({ @a.push(4) if $_ == 1; $_ > 1 }).List, (2, 3, 4),
        'a .grep callback pushes';
    @a = 1, 2, 3;
    is-deeply @a.values.map({ @a = 7, 8 if $_ == 1; $_ }).List, (1, 2, 3),
        'a .map callback assigns';
    @a = 1, 2, 3;
    $_++ for @a.values.map({ $_ });
    is-deeply @a, [2, 3, 4], 'the mapped elements are the containers';
}
{
    my int @a = 3, 1, 2;
    my $r = @a.rotate;
    $r.push(7);
    is $r.raku, 'array[int].new(1, 2, 3, 7)', '.rotate of a native array, stored';
    $r = @a.sort.reverse;
    is $r.raku, 'array[int].new(3, 2, 1)', 'a chain on one';
}
{
    my @a = 1, 2, 3;
    my $s = @a.values;
    is $s[0], 1, 'a partly read Seq';
    is-deeply $s.map({ $_ }).List, (1, 2, 3), '... is mapped from the start';
    $s = @a.values;
    is-deeply $s.grep({ $_ > 1 }, :k).List, (1, 2), 'an adverbed grep';
    throws-like { $s.map({ $_ }).List }, X::Seq::Consumed, '... spends the Seq';
    is-deeply (gather { take $_ for @a.values.map({ $_ }) }).List, (1, 2, 3), 'inside a gather';
}
