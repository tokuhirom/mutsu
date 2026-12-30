use v6;
use Test;

plan 14;

# The targets of a list assignment are found before any of them is written.

{
    my $r = [1, 2]; my $k = $r;
    ($r, $r[0], $r[1]) = 5, 6, 7;
    is-deeply $r, 5, 'the variable gets its value';
    is-deeply $k, [6, 7], '... and the elements are those of the Array it held';
}
{
    my $r = [1, 2]; my $k = $r; my $i = 0;
    ($r, $i, $r[$i]) = 5, 1, 7;
    is-deeply $k, [7, 2], 'a subscript is read before the same assignment writes it';
}
{
    my $r = [1, 2]; my $k = $r;
    ($r, $r[*]) = 5, 6, 7;
    is-deeply $k, [6, 7], 'a slice';
}
{
    my $r = {a => 1}; my $k = $r;
    ($r, $r<b>) = 5, 6;
    is-deeply $k, {a => 1, b => 6}, 'a new key of a hash';
}
{
    my @a = [1, 2], 3; my $k = @a[0];
    (@a[0], @a[0][1]) = 5, 6;
    is-deeply @a, [5, 3], 'an element that holds an Array';
    is-deeply $k, [1, 6], '... whose element is written';
}
{
    my %h = b => [9]; my $k = %h<b>;
    (%h<b>, %h<b>[0]) = {k => 8}, 1;
    is-deeply %h, {b => {k => 8}}, 'the same in a hash';
    is-deeply $k, [1], '... whose Array is written';
}
{
    my class A { has $.x is rw }
    my $r = A.new(x => 1); my $k = $r;
    ($r, $r.x) = 5, 6;
    is $k.x, 6, 'an accessor of the object the variable held';
}
{
    my $node = {v => 1, next => {v => 2}}; my $k = $node;
    ($node<next>, $node) = ($node, $node<next>);
    is $node<v>, 2, 'the element first, then the variable';
    is $k<next><v>, 1, '... links the two';
}
{
    my $a = [1, 2]; my $b = [3, 4]; my $k = $a; my $l = $b;
    ($a, $b, $a[0], $b[0]) = $b, $a, 8, 9;
    is-deeply $k, [8, 2], 'two variables that swap';
    is-deeply $l, [9, 4], '... and their elements';
}
