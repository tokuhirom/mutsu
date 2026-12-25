use v6;
use Test;

# `@a[*]` is a new List of the elements' containers (#23718).

plan 32;

my @a;
sub fresh { @a = 1, 2, 3 }

{
    fresh; my $r = @a[*]; @a.push(5);
    is-deeply $r, $(1, 2, 3), 'a later push does not show';
    fresh; $r = @a[*]; @a = ();
    is-deeply $r, $(1, 2, 3), 'a later whole-array assignment does not show';
    fresh; $r = @a[*]; @a[0] = 9;
    is-deeply $r, $(9, 2, 3), 'a later element assignment shows';
    fresh; $r = @a[*]; $r[0] = 7;
    is-deeply @a, [7, 2, 3], 'a write to an element of the slice reaches the array';
    fresh; $r := @a[*]; @a.shift;
    is-deeply $r, (1, 2, 3), 'a bound slice does not shrink either';
}
{
    my Int @t = 1, 2;
    is @t[*].^name, 'List', 'the slice of a typed array is a plain List';
    is-deeply @t[*], (1, 2), '... with its values';
    nok @t[*] ~~ Positional[Int], '... and no element type';
    my @d is default(7) = 1, 2;
    @d[3] = 1;
    is-deeply @d[*], (1, 2, 7, 1), 'a hole reads as the default';
}
{
    fresh; sub f { @a[*] }; my $r = f; @a[0] = 9; @a.push(4);
    is-deeply $r, $(9, 2, 3), 'returned by a routine';
    fresh; my %h = x => @a[*]; %h<x>[1] = 8; @a.push(5);
    is-deeply @a, [1, 8, 3, 5], 'as a hash value';
    is-deeply %h<x>, $(1, 8, 3), '... which keeps its length';
    class Q { has $.x }
    fresh; my $q = Q.new(x => @a[*]); @a[0] = 9; @a.push(3);
    is-deeply $q.x, $(9, 2, 3), 'as an attribute';
    fresh; $r = \(@a[*]); @a.push(3);
    is-deeply $r[0], (1, 2, 3), 'in a Capture';
}
{
    fresh; (@a[*])[0]++;
    is-deeply @a, [2, 2, 3], '(@a[*])[0]++';
    fresh; @a[*][0] = 9;
    is-deeply @a, [9, 2, 3], '@a[*][0] = 9';
    fresh; @a[*][0, 1] = 8, 9;
    is-deeply @a, [8, 9, 3], '@a[*][0, 1] = 8, 9';
    fresh; my $p := @a[*][0]; $p = 7;
    is-deeply @a, [7, 2, 3], '$p := @a[*][0]';
    fresh; @a[*].map({ $_++ }).eager;
    is-deeply @a, [2, 3, 4], '.map writes';
    fresh; @a[*].first(2)++;
    is-deeply @a, [1, 3, 3], '.first writes';
    fresh; sub raw(\x) { x[0] = 9 }; raw(@a[*]);
    is-deeply @a, [9, 2, 3], 'a raw parameter';
    fresh; sub pos(@x) { @x[0, 1] = @x[1, 0] }; pos(@a[*]);
    is-deeply @a, [2, 1, 3], 'an @ parameter';
    fresh; sub rw($x is rw) { $x = 7 }; rw(@a[*][1]);
    is-deeply @a, [1, 7, 3], 'an element for an rw parameter';
}
{
    fresh; $_++ for @a[*];
    is-deeply @a, [2, 3, 4], 'for writes';
    fresh; for @a[*] { @a.push(4) }
    is-deeply @a, [1, 2, 3, 4, 4, 4], 'for does not see what its body pushes';
    fresh; @a[*] = @a[*].reverse;
    is-deeply @a, [3, 2, 1], 'assigned to itself';
}
{
    my int @n = 1, 2, 3;
    my $r = @n[*]; @n.push(4);
    is-deeply $r.List, (1, 2, 3, 4), 'the slice of a native array is the array';
    $_++ for @n[*];
    is-deeply @n.List, (2, 3, 4, 5), 'and a loop writes it';
    my @m[2;2] = (1, 2), (3, 4);
    is-deeply @m[*], (1, 2, 3, 4), 'a shaped array gives its leaves';
}
{
    is-deeply (1..3)[*], (1, 2, 3), 'the slice of a Range';
    my $l = (1, 2, 3);
    is-deeply $l[*], (1, 2, 3), 'the slice of a List';
    my %h = a => 1;
    my $r = %h{*}; %h<a> = 5; %h<b> = 9;
    is-deeply $r, $(5,), '%h{*} holds the values\' containers';
}
