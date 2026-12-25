use Test;

plan 11;

# An element made by `.item` steps from its value.
{
    my @a = [2, 3].map({ $_.item });
    @a»++;
    is-deeply @a, [3, 4], '»++ on items';
    @a»--;
    @a»--;
    is-deeply @a, [1, 2], '»-- on items';
}
{
    my $l = [1.item, 2.5.item, 'az'.item];
    my @old = $l»++;
    is $l.join(' '), '2 3.5 ba', 'every kind of value steps';
    is @old.join(' '), '1 2.5 az', '»++ answers the values before';
}
{
    my $n = [[2, 3],].map({ .map({ $_.item }).Array.item }).Array;
    $n»++;
    is $n.gist, '[[3 4]]', '»++ goes down to nested items';
    ++«$n;
    is $n.gist, '[[4 5]]', '++« too';
}

# `[\minmax]` starts with the range of the first value.
is-deeply ([\minmax] 2,).List, (2..2,), '[\minmax] of one value';
is-deeply ([\minmax] 9, 2, 5).List, (9..9, 2..9, 2..9), '[\minmax] of three';
is-deeply ([\minmax] (1..3,)).List, (1..3,), '[\minmax] of a range';
is-deeply ([\minmax] ()).List, (), '[\minmax] of nothing';
is-deeply ([\max] 2,).List, (2,), '[\max] keeps the value';
