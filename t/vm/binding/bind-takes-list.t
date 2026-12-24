use Test;

# A bind takes the whole comma list on its right, wherever it is written (#23521).

plan 24;

sub count(*@items) { @items.elems }
sub first(\x) { x.list }

{
    my @a;
    @a[0] := 8, 9;
    is-deeply @a[0], (8, 9), 'one element is bound to the list';
    my @i = 0, 1;
    @a[@i] := 8, 9;
    is-deeply @a.List, (8, 9), 'a slice named by an array takes one item each';
    @a[^2] := 6, 7;
    is-deeply @a.List, (6, 7), 'a slice named by a range';
    @a[(0, 1)] := 4, 5;
    is-deeply @a.List, (4, 5), 'a slice named by a parenthesized list';
}
{
    my %h;
    my @k = <a b>;
    %h{@k} := 8, 9;
    is-deeply %h<a b>, (8, 9), 'a hash slice named by an array';
    %h<x> := 1, 2;
    is-deeply %h<x>, (1, 2), 'one hash element';
}
{
    my @a;
    my @i = 0, 1;
    is count(@a[@i] := 8, 9), 2, 'a slice bind as the argument of a call';
    is-deeply @a.List, (8, 9), 'which binds every item';
    is count($ = 0, @a[0]), 2, 'an item assignment stops at the comma';
    my $x;
    count($x := 8, 9);
    is-deeply $x, (8, 9), 'a scalar bound in an argument takes the list';
    my $y = do { @a[@i] := 5, 6 };
    is-deeply $y, (5, 6), 'the last statement of a do block';
    @a[@i] := 1, 2 if True;
    is-deeply @a.List, (1, 2), 'with a statement modifier';
}
{
    my @b;
    is-deeply first(@b[0, (1, 2)] := 1 ... *), (1, (2, 3)), 'a slice bind to a sequence';
    is-deeply @b.List, (1, 2, 3), 'binds the elements';
    ok so(@b[0, (1, 2)] := 4, (5, 6)), 'inside so()';
    is @b[0], 4, 'inside so(), bound';
    nok not(@b[0, (1, 2)] := 1, (2, 3)), 'inside not()';
}
{
    my @b;
    is count(@b = 1, 2 ... 5), 5, 'a list assignment takes a sequence';
    is-deeply @b.List, (1, 2, 3, 4, 5), 'the array holds it';
    is count(0, @b = 1 ... 3), 4, 'as a later argument';
    count 0, @b = 1, 2 ... 4;
    is-deeply @b.List, (1, 2, 3, 4), 'without parentheses';
    count @b = 5, 6;
    is-deeply @b.List, (5, 6), 'a plain list without parentheses';
    is count(@b[0] = 4, 5), 1, 'an element of an array takes the list as one item';
    is-deeply @b[0], (4, 5), 'and holds it';
}
