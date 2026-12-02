use Test;

# `$list[a..b]` of a plain List takes a fast path (#19686). Every other shape
# keeps the general subscript path, and both answer the same.

plan 14;

my $l = (10, 20, 30, 40, 50);
is-deeply $l[1..3], (20, 30, 40), 'an itemized List sliced by a Range';
is-deeply (10, 20, 30)[0..1], (10, 20), 'a List literal sliced by a Range';
is-deeply $l[1..^3], (20, 30), 'an end-exclusive Range';
is $l[1..3].WHAT.raku, 'List', 'the slice is a List';
is-deeply $l[3..10], (40, 50, Nil, Nil, Nil, Nil, Nil, Nil), 'past the end is Nil, as before';
is-deeply $l[2..1], (), 'an empty Range selects nothing';
is-deeply $l[0..0], (10,), 'a one-element Range';
sub f($a, $b, $c) { "$a-$b-$c" }
is f(|$l[1..3]), '20-30-40', 'a slice slipped into a call';

{
    my $x = 1;
    my $c = ($x, 2, 3);
    is-deeply $c[0..1], (1, 2), 'a List holding a container slices through the general path';
}
{
    my @a = 1, 2, 3, 4;
    my @s := @a[1..2];
    is-deeply @s.List, (2, 3), 'an Array slice is unaffected';
    @a[1..2] = 8, 9;
    is-deeply @a, [1, 8, 9, 4], '... and still assigns through';
}

{
    my $n = 0;
    multi postcircumfix:<[ ]>(List $l, Range $r) { $n++; 'mine' }
    is (1, 2, 3)[0..1], 'mine', 'a user postcircumfix outranks the fast path';
    is $n, 1, '... and is called';
}
is-deeply (1, 2, 3, 4).Seq.list[1..2], (2, 3), 'a reified Seq list slices';
