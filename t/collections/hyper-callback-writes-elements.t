use v6;
use Test;

# The callback of a parallel `.map`/`.grep` binds the elements of an Array
# themselves, so what it writes reaches the array.

plan 25;

sub bump($x is rw) { $x++ }

{
    my @a = 1, 2, 3;
    my @r = @a.hyper.map({ $_++ });
    is-deeply @a, [2, 3, 4], 'hyper.map writes the topic';
    is-deeply @r, [1, 2, 3], '... and keeps what the callback returned';
}
{
    my @a = 1, 2, 3;
    my @r = @a.race.map({ $_ *= 2 });
    is-deeply @a, [2, 4, 6], 'race.map writes the topic';
    @r[0] = 9;
    is-deeply @a, [2, 4, 6], '... and the results are not the elements';
}
{
    my @a = 1, 2, 3;
    my @r = @a.hyper.map(-> $x is rw { $x++ });
    is-deeply @a, [2, 3, 4], 'an `is rw` parameter';
    @r = @a.hyper.map(-> \x { x = 7 });
    is-deeply @a, [7, 7, 7], 'a sigilless parameter';
    @r = @a.hyper.map({ bump($_) });
    is-deeply @a, [8, 8, 8], 'the topic handed to a routine that writes it';
    @r = @a.hyper.map(&bump);
    is-deeply @a, [9, 9, 9], 'a routine as the callback';
    @r = @a.hyper.map(*++);
    is-deeply @a, [10, 10, 10], 'a WhateverCode';
}
{
    my @a = 1, 2, 3, 4;
    my @r = @a.hyper.map(-> $x is rw, $y { $x = $y });
    is-deeply @a, [2, 2, 4, 4], 'two parameters, one written';
}
{
    my @a = 1, 2, 3;
    my @r = @a.hyper.grep({ $_++ > 1 });
    is-deeply @a, [2, 3, 4], 'hyper.grep writes the topic';
    is-deeply @r, [3, 4], '... and selects the elements as they are after it';
    @r = @a.hyper.grep({ $_++ > 2 }, :k);
    is-deeply @a, [3, 4, 5], '... also with an adverb';
}
{
    my @a = 1 .. 100;
    my @r = @a.hyper(:batch(7), :degree(3)).map({ $_++ });
    is-deeply @a, [2 .. 101], 'with :batch and :degree';
    @a = 1 .. 1500;
    @r = @a.race.map({ $_++ });
    is-deeply @a, [2 .. 1501], 'a long array';
}
{
    my int @n = 1, 2, 3;
    my @r = @n.hyper.map({ $_++ });
    is @n.join(' '), '2 3 4', 'a native array';
    my @s[3] = 1, 2, 3;
    @r = @s.hyper.map({ $_++ });
    is @s.join(' '), '2 3 4', 'a shaped array';
    my @l[1200] = 1 .. 1200;
    @r = @l.hyper.map({ $_++ });
    is @l[0, 1199].join(' '), '2 1201', 'a long shaped array';
    my Int @t = 1, 2, 3;
    dies-ok { @r = @t.hyper.map({ $_ = 'x' }) }, 'a typed array refuses a wrong value';
}
{
    my @a = 1, 2, 3;
    hyper for @a { $_++ }
    is-deeply @a, [2, 3, 4], 'hyper for';
    race for @a { $_++ }
    is-deeply @a, [3, 4, 5], 'race for';
    for @a.hyper { $_++ }
    is-deeply @a, [4, 5, 6], 'for over a HyperSeq';
}
{
    my @a = 1, 2, 3;
    my $h = @a.hyper;
    @a[0] = 9;
    my @r = $h.map({ $_ });
    is-deeply @r, [9, 2, 3], 'the elements are read when the callback runs';
}

dies-ok { my @r = (1, 2).hyper.map({ $_++ }) }, 'the elements of a List are immutable';
dies-ok { my @r = (1 .. 3).hyper.map({ $_++ }) }, 'so are those of a Range';
