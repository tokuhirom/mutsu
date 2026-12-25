# `.map`, `.grep` and `.first` on an expression, a Range and a named array:
# the calls a site answers without the general method dispatch, and a `.first`
# whose block runs without a loop of its own.
use Test;

plan 52;

# -- An expression as the receiver
class Box {
    has @.items;
    has $.n = 3;
    method doubled  { self.items.map({ $_ * 2 }).List }
    method big      { self.items.grep({ $_ > 1 }).List }
    method two      { self.items.first({ $_ == 2 }) }
    method bump     { self.items.map({ $_++ }).eager }
    method squares  { (^$!n).map({ $_ ** 2 }).List }
}
my $box = Box.new(items => [1, 2, 3]);
for ^3 {
    is-deeply $box.doubled, (2, 4, 6), 'map on an accessor';
    is-deeply $box.big, (2, 3), 'grep on an accessor';
    is $box.two, 2, 'first on an accessor';
    is-deeply $box.squares, (0, 1, 4), 'map on a Range';
}
$box.bump;
is-deeply $box.items, [2, 3, 4], 'the block writes the elements of the accessor';
{
    my @l = [1, 2, 3], [4, 5];
    @l[0].map({ $_ = 9 }).eager;
    is-deeply @l[0], [9, 9, 9], 'the block writes the elements of an element';
}
dies-ok { (1, 2).map({ $_ = 3 }).eager }, 'a List has no containers to write';

# -- Ranges
is-deeply (1..4).grep(* %% 2).List, (2, 4), 'grep on a Range';
is (1..^5).first(* > 2), 3, 'first on a Range';
is (1..5).first(* > 2, :end), 5, 'first :end on a Range';
is-deeply (1^..4).map(-> $a, $b? { $a }).List, (2, 4), 'map with an optional parameter';
is-deeply (1..*).map(* * 2).head(3).List, (2, 4, 6), 'an endless Range stays lazy';
is-deeply (1..Inf).grep(* %% 5).head(2).List, (5, 10), 'grep on an endless Range';
is-deeply ('a'..'c').map(*.uc).List, <A B C>, 'a Range of strings';
is-deeply (0.5..2).map({ $_ }).List, (0.5, 1.5), 'a Range of Rats';

# -- .first on a named array
my @a = 5, 3, 8, 1;
is @a.first({ $_ < 5 }), 3, 'a topic block';
is @a.first(-> $x { $x > 5 }), 8, 'a parameter';
is @a.first(* == 1), 1, 'a WhateverCode';
is-deeply @a.first({ $_ > 10 }), Nil, 'no match';
is @a.first({ $_ < 5 }, :end), 1, ':end';
is @a.first({ $_ < 5 }, :k), 1, ':k';
{
    my @b = 1, 2, 3;
    @b.first(* == 2) = 20;
    is-deeply @b, [1, 20, 3], 'the answer is the element container';
    my $r := @b.first(* > 10);
    $r = 7;
    is-deeply @b, [1, 7, 3], 'binding the answer';
    @b.first({ $_ = 0; True });
    is-deeply @b, [0, 7, 3], 'the block writes the element';
}
{
    my $seen = 0;
    my @b = 1 .. 40;
    is @b.first({ $seen++; $_ == 30 }), 30, 'a match past the first chunk';
    is $seen, 30, 'one call an element';
    is @b.first({ next if $_ < 4; True }), 4, 'next';
    is @b.first({ last if $_ == 6; False }), 6, 'last';
    is @b.first({ when 5 { True }; default { False } }), 5, 'when';
}
{
    my @w = <apple berry cherry>;
    is @w.first(/rr/), 'berry', 'a regex';
    is @w.first({ m/ch(.)/ }), 'cherry', 'a block answering a Match';
    my @p = (a => 1), (b => 2);
    is @p.first({ .value == 2 }).key, 'b', 'a Pair';
    is @p.first(-> $p { $p.key eq 'b' }).value, 2, 'a Pair as a parameter';
}

# -- Where the elements are not the Array's own
{
    my @s[2;2] = (1, 2), (3, 4);
    is @s.first(* > 2), 3, 'a shaped array gives its leaves to first';
    is-deeply @s.grep(* > 2).List, (3, 4), 'and to grep';
    my @b = 1, 2, 3;
    my $got = @b.first({ @b = 7, 8, 9 if $_ == 1; $_ == 3 });
    is $got, 3, 'a block that assigns the array scans the elements it held';
    my @c = 1, 2, 3;
    my @seen;
    @c.first({ @seen.push($_); @c.push(4) if $_ == 1; False });
    is-deeply @seen, [1, 2, 3, 4], 'a pushed element is scanned';
}

# -- A named hash
{
    my %h = a => 1, b => 2, c => 3;
    is-deeply %h.map({ .value }).sort.List, (1, 2, 3), 'map over the pairs of a hash';
    is-deeply %h.grep({ .value > 1 }).map(*.key).sort.List, <b c>, 'grep over them';
    is %h.first({ .value == 2 }).key, 'b', 'first over them';
    is-deeply %h.first({ .value == 9 }), Nil, 'first without a match';
    %h.map({ .value++ }).eager;
    is-deeply %h, %(a => 2, b => 3, c => 4), 'the block writes the values of the hash';
    is-deeply %h.map({ .key => .value * 2 }).Hash, %(a => 4, b => 6, c => 8), 'a block answering Pairs';
    my %m is Map = x => 1;
    is-deeply %m.map({ .value }).List, (1,), 'an immutable Map';
}
