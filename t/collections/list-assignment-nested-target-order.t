use v6;
use Test;

# The subscripts of the targets of a list assignment run from left to right,
# once each, before the right side.

plan 8;

my @order;
sub f($x) { @order.push: $x; $x }

{
    my @a;
    (@a[f 1][f 2], my $x) = f(3), f(4);
    is-deeply @order, [1, 2, 3, 4], 'two positional subscripts';
    is @a[1][2], 3, '... name the element';
    is $x, 4, '... and the next target gets its value';
}
{
    @order = ();
    my %h;
    (%h{f 1}{f 2}{f 5}, my $x) = f(3), f(4);
    is-deeply @order, [1, 2, 5, 3, 4], 'three associative subscripts';
    is-deeply %h, %(1 => { 2 => { 5 => 3 } }), '... name the element';
}
{
    @order = ();
    my @a;
    (@a[f 0][1], @a[f 1][0]) = f(3), f(4);
    is-deeply @order, [0, 1, 3, 4], 'two targets';
    is @a[0][1], 3, 'the first target';
    is @a[1][0], 4, 'the second target';
}
