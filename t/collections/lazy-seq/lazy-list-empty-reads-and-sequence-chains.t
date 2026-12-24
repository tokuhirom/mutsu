use v6;
use Test;

# What the RakuLaws files about endless lists still showed (#23527).

plan 25;

# A gather runs only as far as a subscript asks.
{
    my $made = 0;
    my $s = gather { loop { $made++; take $made } };
    is $s[^0].elems, 0, 'an empty range subscript of an endless gather';
    my $k = 0;
    is $s[^$k].elems, 0, 'a computed one';
    is $made, 0, 'nothing was made for either';
    is-deeply $s[0^..2].List, (2, 3), 'a range that excludes its start';
    is-deeply $s[0^..^3].List, (2, 3), 'a range that excludes both ends';
    is $made, 3, 'three elements were made for them';
}
{
    my $made = 0;
    my $s = gather { loop { $made++; take $made } };
    is $s.head(0).elems, 0, '.head(0) of an endless gather';
    is $made, 0, '.head(0) makes nothing';
}

# A chain of `...` with lists between the operators.
is-deeply (3, 6 ... 9 ... 13, 17 ... 29).List,
    (3, 6, 9, 10, 11, 12, 13, 17, 21, 25, 29), 'a chain with a list of seeds in the middle';
is-deeply (1 ... 3 ... 7, 14).List, (1, 2, 3, 4, 5, 6, 7, 14), 'a chain that ends in a list';
{
    my @a = 1 ... 4 ... 1;
    is-deeply @a, [1, 2, 3, 4, 3, 2, 1], 'a chain assigned without parentheses';
    my @b = 1, 2 ... 4 ... 1;
    is-deeply @b, [1, 2, 3, 4, 3, 2, 1], 'the same with two seeds';
}

# Rolling from nothing.
is bag().roll(*).elems, 0, 'an empty Bag rolls an empty Seq';
is mix().roll(Inf).elems, 0, 'an empty Mix';
is ().roll(*).elems, 0, 'an empty List';
is bag('a').roll(*)[^3].join, 'aaa', 'a Bag with an element rolls for ever';

is MixHash.new('a').Mix.^name, 'Mix', 'MixHash.new.Mix is a Mix';
is BagHash.new('a').Bag.^name, 'Bag', 'BagHash.new.Bag is a Bag';
is SetHash.new('a').Set.^name, 'Set', 'SetHash.new.Set is a Set';

{
    my @a = 1..6;
    is-deeply @a.splice(<2>, *-1).List, (3, 4, 5), 'splice with an allomorph and a callable';
    is-deeply @a, [1, 2, 6], 'and what it leaves';
}

# The items of a range are values.
{
    my $r = 1..3;
    throws-like { for $r.list { $_ = 1 } }, Exception, message => /immutable/, 'for $range.list';
    throws-like { for @$r { $_ = 1 } }, Exception, message => /immutable/, 'for @$range';
    throws-like { for $r.values { $_ = 1 } }, Exception, message => /immutable/, 'for $range.values';
    my $a = [1, 2, 3];
    for $a.list { $_ = 1 }
    is-deeply $a, [1, 1, 1], 'an array in the same variable stays writable';
}
