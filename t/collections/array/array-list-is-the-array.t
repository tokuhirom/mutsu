use Test;

# `.list`, `.eager` and `.cache` of an Array answer the Array itself, whatever
# the program does with the answer.

plan 22;

{
    my @a = 1, 2, 3;
    my $l = @a.list;
    $l.push(4);
    is-deeply @a, [1, 2, 3, 4], '`my $l = @a.list` holds the Array';
    is $l.WHAT.^name, 'Array', '... which it is';
    $l[0]++;
    is-deeply @a, [2, 2, 3, 4], '... and writes';
}

for <eager cache> -> $method {
    my @a = 1, 2, 3;
    my $l = $method eq 'eager' ?? @a.eager !! @a.cache;
    $l.push(4);
    is-deeply @a, [1, 2, 3, 4], ".$method holds the Array";
}

{
    my @a = 1, 2, 3;
    my $l = @a.eager;
    $l.push(4);
    my $m = @a.cache;
    $m.push(5);
    my $n = @a.list.eager;
    $n.push(6);
    is-deeply @a, [1, 2, 3, 4, 5, 6], 'each of them, directly and in a chain';
}

{
    my @a = 1, 2, 3;
    my $l := @a.list;
    $l.push(4);
    my @b := @a.list;
    @b.push(5);
    is-deeply @a, [1, 2, 3, 4, 5], 'a binding holds the Array';
}

{
    my @a = 1, 2, 3;
    my $l;
    $l = @a.list;
    $l.push(4);
    my %h;
    %h<x> = @a.list;
    %h<x>.push(5);
    is-deeply @a, [1, 2, 3, 4, 5], 'an assignment holds the Array';
}

{
    my @a = 1, 2, 3;
    my $p = (@a.list, 2);
    $p[0].push(4);
    is-deeply @a, [1, 2, 3, 4], 'a list literal holds the Array';
    my @p = @a.list, 5;
    @p[0].push(9);
    is-deeply @a, [1, 2, 3, 4, 9], 'an array of it too';
}

{
    my @a = 1, 2, 3;
    @a.list[0] = 9;
    @a.list[1]++;
    is-deeply @a, [9, 3, 3], 'a subscript of it writes the Array';
}

# The methods after it still hand out the element containers.
{
    my @a = 1, 2, 3;
    $_++ for @a.list;
    $_++ for @a.eager;
    $_++ for @a.cache.list;
    is-deeply @a, [4, 5, 6], 'a loop over it writes the elements';
    $_++ for @a.list.reverse;
    is-deeply @a, [5, 6, 7], '... and over .list.reverse';
    $_++ for @a.list.map({ $_ });
    is-deeply @a, [6, 7, 8], '... and over .list.map';
    $_++ for reverse @a.list;
    is-deeply @a, [7, 8, 9], '... and over reverse(.list)';
    $_++ for map { $_ }, @a.list;
    is-deeply @a, [8, 9, 10], '... and over map(..., .list)';
    my $r = @a.list.skip(1);
    $r[0] = 0;
    is-deeply @a, [8, 0, 10], 'a stored .list.skip writes the element';
}

# `.rotate` answers a Seq, stored or not.
{
    my @a = 1, 2, 3;
    my $r = @a.rotate(1);
    is $r.WHAT.^name, 'Seq', 'a stored .rotate is a Seq';
    $r[0] = 9;
    is-deeply @a, [1, 9, 3], '... of the element containers';
    my $s = @a.rotate(1).reverse;
    $s[0] = 7;
    is-deeply @a, [7, 9, 3], '... also behind another method';
    @a.rotate(1)[0] = 5;
    is-deeply @a, [7, 5, 3], 'an element of a .rotate is the container';
    $_++ for @a.rotate(1);
    $_++ for @a.rotate(1).skip(1);
    is-deeply @a, [9, 6, 5], 'a loop over it writes the elements';
}
