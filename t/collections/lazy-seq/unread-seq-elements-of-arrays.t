use v6;
use Test;

# A Seq among the elements of an Array stays unread until it is asked for its
# elements, and a list literal with a slipped lazy list can be read many times.

plan 22;

{
    my @a = [0, (1..Inf, 5).flat];
    is-deeply @a[1].head(3).List, (1, 2, 3), 'a .flat without an end';
    is @a.elems, 2, '... is one element';
    is @a[1].^name, 'Seq', '... a Seq';
}
{
    my @a = [0, (gather { loop { take $++ } })];
    is-deeply @a[1].head(3).List, (0, 1, 2), 'a gather without an end';
}
{
    my $n = 0;
    my @a = [0, (gather { $n++; take 1; take 2 })];
    is $n, 0, 'the gather has not run';
    is-deeply @a[1].cache.List, (1, 2), '... and gives its elements';
    is $n, 1, '... once';
    is @a.gist, '[0 (1 2)]', '... and keeps them';
}
{
    my $x = 1;
    my @a = [0, (gather { take $x })];
    $x = 2;
    is @a.gist, '[0 (2)]', 'it reads what is there when it runs';
}

# `flat` around such an element.
{
    is-deeply (flat $(0, (1..Inf, 5).flat, 9)).head(6).List, (0, 1, 2, 3, 4, 5),
        'flat of an itemized List with an endless .flat';
    my $l = (0, (gather { take 1; take 2 }), 9);
    is-deeply (flat $l).List, (0, 1, 2, 9), 'flat of an itemized List with a gather';
    my $m = (0, (1, 2).map(* + 1), 9);
    is-deeply (flat $m).List, (0, 2, 3, 9), '... and with a .map';
    is-deeply (flat $(0, $(1, 2), (3, 4))).List, (0, $(1, 2), 3, 4), 'an item in it stays one';
}

# A list literal with a slipped lazy list is a List.
{
    my $l = (0, |(1..Inf).grep(* %% 2), 9);
    is $l.^name, 'List', 'the literal is a List';
    is-deeply $l.flat.head(3).List, (0, 2, 4), '.flat reads it';
    is-deeply $l.flat.head(3).List, (0, 2, 4), '... twice';
    is-deeply $l.map(* + 1).head(2).List, (1, 3), '.map reads it';
    is-deeply $l.map(* + 1).head(2).List, (1, 3), '... twice';
    is $l[3], 6, 'so does a subscript';
    is-deeply $l.Seq.head(2).List, (0, 2), '... and .Seq';
}

# Reading a lazy array from its start.
{
    my @a = lazy (1..100_000);
    is @a.head(500).elems, 500, 'the first elements of a lazy array';
    is @a.head(500).sum, 125_250, '... and their values';
}
