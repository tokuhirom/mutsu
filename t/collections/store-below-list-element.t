use Test;

# A `List` has the elements it was made of: nothing is created past its end,
# and its values do not step.

plan 24;

{
    my @a := (1, 2, 3);
    my $ro = X::Assignment::RO;
    throws-like { @a[4][1] = 5 }, $ro, 'a nested store past the end';
    throws-like { @a[4]<x> = 5 }, $ro, '... below a key';
    throws-like { @a[4][1][2] = 5 }, $ro, '... three levels deep';
    throws-like { @a[4]<x> += 5 }, $ro, '... with an operator';
    dies-ok { @a[4][0]++ }, '... with a step';
    dies-ok { @a[4][0].push(1) }, '... with a push';
    my $l = (1, 2, 3);
    throws-like { $l[4][1] = 5 }, $ro, 'a List in a scalar';
    my @b = (1, 2, 3),;
    throws-like { @b[0][4][1] = 5 }, $ro, 'a List in an array';
    is-deeply @a, (1, 2, 3), 'the List stays';
    is-deeply $l, (1, 2, 3), '... and so does that of the scalar';
}
{
    my @a := (1, [2, 3], 3);
    @a[1][1] = 5;
    is-deeply @a[1], [2, 5], 'an Array inside a List is writable';
    @a[1][3][0] = 6;
    is @a[1][3][0], 6, '... and grows';
}
{
    my @a := (1, 2, 3);
    throws-like { ++«@a }, X::Multi::NoMatch, '++« on a List';
    throws-like { --«@a }, X::Multi::NoMatch, '--« on a List';
    is-deeply @a, (1, 2, 3), '... leaves it alone';
    my ($x, $y) = 1, 2;
    ++«($x, $y);
    is-deeply ($x, $y), (2, 3), '++« on a List of variables steps them';
    my @m = 1, 2;
    ++«@m;
    is-deeply @m, [2, 3], '++« on an Array';
}
{
    my @a = 1;
    @a[1] ,= 4;
    is-deeply @a[1], $((), 4), ',= on a missing element starts from the empty list';
    my %h;
    %h<a> ,= 4;
    is-deeply %h<a>, $((), 4), '... on a missing key';
    my @l;
    @l ,= 4;
    is @l.elems, 2, '... while an array holds itself';
}
{
    my int @a = 1, 2, 3;
    is (@a[1, 2] = 8, 9).^name, 'array[int]', 'a slice assignment to a native array answers one';
    is (@a[*] = 0, 0, 0).^name, 'array[int]', '... of the whole array';
    is-deeply @a, array[int].new(0, 0, 0), '... and stores';
    my @b = 1, 2;
    is (@b[0, 1] = 8, 9).^name, 'List', 'an ordinary array answers a List';
}
