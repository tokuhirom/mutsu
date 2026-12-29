use Test;

# `temp` and `let` inside the list on the left of an assignment.

plan 14;

my ($x, $y) = 1, 2;
{
    (temp $x, $y) = 5, 6;
    is-deeply ($x, $y), (5, 6), 'both are assigned';
}
is-deeply ($x, $y), (1, 6), 'only the `temp` one is restored';
{
    ($x, temp $y) = 7, 8;
    is-deeply ($x, $y), (7, 8), 'the last one';
}
is-deeply ($x, $y), (7, 6), '... is restored';
my @a = 1, 2;
my %h = k => 1;
{
    (temp @a[0], temp %h<k>, temp @a[1]) = 5, 6, 7;
    is-deeply @a, [5, 7], 'elements';
    is %h<k>, 6, '... of a hash';
}
is-deeply (@a, %h), ([1, 2], (my % = k => 1)), '... are restored';
{
    (temp $x, temp @a) = 5, 6, 7;
    is-deeply ($x, @a), (5, [6, 7]), 'an array takes the rest';
}
is-deeply ($x, @a), (7, [1, 2]), '... and is restored';
{
    (let $x, $y) = 3, 4;
    Nil;
}
is-deeply ($x, $y), (7, 4), '`let` restores when the block fails';
class Point { has $.x is rw = 1 }
my $p = Point.new;
{
    (temp $p.x, $y) = 5, 6;
    is $p.x, 5, 'an attribute';
}
is $p.x, 1, '... is restored';
{
    my $r = ((temp $x, $y) = 1, 2);
    is-deeply $r, $(1, 2), 'the value of the assignment';
}
is-deeply (($x, *, $y) = 1, 2, 3).elems, 3, 'a `*` is an element of the value';
