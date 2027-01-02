use Test;

# `.grep` over an array of more than a few elements: the result's elements are
# the array's containers, whether or not the matcher can store anything.

plan 15;

sub fresh { (1..20).map(* % 7).Array }

{
    my @a = fresh;
    $_ = 50 for @a.grep({ $_ %% 3 });
    is @a.join(' '), '1 2 50 4 5 50 50 1 2 50 4 5 50 50 1 2 50 4 5 50', 'a matched element is written through $_';
}
{
    my @a = fresh;
    my $s = @a.grep(* > 5);
    @a[5] = 42;
    is $s.list.join(' '), '42 6 6', 'the matcher runs when the result is read';
}
{
    my @a = fresh;
    my @r := @a.grep({ $_ == 2 }).list;
    is @r.elems, 3, 'the result is read';
    @a[1] = 11;
    is @r.join(' '), '11 2 2', 'the result sees a later store into the array';
    @r[1] = 12;
    is @a[8], 12, 'and the array one into the result';
}
{
    my @a = fresh;
    my @r = @a.grep(* == 2);
    @r[0] = 9;
    is @a[1], 2, 'an assigned copy is on its own';
}
{
    my @a = fresh;
    @a[3]:delete;
    my @r = @a.grep({ !.defined }, :k);
    is @r.join(' '), '3', 'a deleted element matches';
    $_ = 8 for @a.grep({ !.defined });
    is @a[3], 8, 'and takes a value';
}
{
    my @a = fresh;
    my @r = @a.grep({ @a[0] = 9; $_ > 5 });
    is @a[0], 9, 'a store by the array\'s own name stays';
    is @r.elems, 4, 'and the matcher sees it in the element';
}
{
    my @a = fresh;
    my @r = @a.grep({ $_ = 8 if $_ == 3; True });
    is @a.grep(8).elems, 3, 'a store through the matcher\'s $_ stays';
}
# A WhateverCode called where `$_` of the caller is a container.
{
    my @a = 3, 1, 2;
    my $n = 0;
    is @a.map({ $n++; $_ }).toggle(* > 1).join(' '), '3', '.toggle over a .map that hands on its $_';
    is @a.map({ $n++; $_ }).toggle(* > 1, * < 3).join(' '), '3 2', '.toggle with two conditions';
    is $n, 5, 'the .map block ran for the elements that were read';
    my @o;
    for @a { my &f = * * 10 + $_; @o.push: f(1), f($_), $_ }
    is @o.join(' '), '13 33 3 11 11 1 12 22 2', 'its argument is apart from the caller\'s $_';
}
