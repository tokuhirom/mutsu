use v6;
use Test;

# An array or a hash in a list assignment takes what is left of the list, and
# it does so last. A scalar after it gets nothing, but a slice or a list of
# variables takes its values first, and so do the scalars after that one.

plan 27;

{
    my %h; my @x;
    (%h<a>, @x, %h<b>) = 1, 2, 3;
    is-deeply @x, [2, 3], 'the array takes the rest';
    is-deeply %h, {a => 1, b => Any}, 'an element after it gets nothing';
}
{
    my @a = 7, 8, 9; my @x;
    (@a[0], @x, @a[1], @a[2]) = 1, 2, 3;
    is-deeply @a, [1, Any, Any], 'nor do two elements';
    is-deeply @x, [2, 3], 'the array has the rest';
}
{
    my Int @a = 7, 8; my @x;
    (@x, @a[*-1]) = 1, 2, 3;
    ok @a[1] === Int, 'a typed element is reset to its type';
}
{
    my class A { has $.x is rw = 4 }
    my $o = A.new; my @x;
    (@x, $o.x) = 1, 2, 3;
    nok $o.x.defined, 'an accessor after the array gets nothing';
}
{
    my @a = 7, 8, 9; my @x;
    (@x, @a[0, 1]) = 1, 2, 3;
    is-deeply @a, [1, 2, 9], 'a slice after the array takes its values';
    is-deeply @x, [3], 'and the array what they leave';
}
{
    my @a = 7, 8, 9; my @x;
    (@x, @a[0, 1]) = 1;
    is-deeply @a, [1, Any, 9], 'a list shorter than the slice';
    is-deeply @x, [], 'leaves the array empty';
}
{
    my @a = 7, 8, 9; my @x; my $z;
    ($z, @x, @a[^2]) = 1, 2, 3, 4;
    is $z, 1, 'a scalar before both';
    is-deeply @a, [2, 3, 9], 'a slice only the run time sizes';
    is-deeply @x, [4], 'the rest after it';
}
{
    my @a = 7, 8, 9; my (@x, $z);
    (@x, @a[0, 1], $z) = 1, 2, 3, 4;
    is $z, 3, 'a scalar after the slice takes a value again';
    is-deeply @x, [4], 'before the array does';
}
{
    my @a = 7, 8, 9; my (@x, $z, @none);
    (@x, @a[@none], $z) = 1, 2, 3;
    nok $z.defined, 'not after an empty slice';
    is-deeply @x, [1, 2, 3], 'and the array has everything';
}
{
    my sub one { 1 }
    my @a = 7, 8, 9; my (@x, $z);
    (@x, @a[one()], $z) = 1, 2, 3;
    is-deeply @a, [7, Any, 9], 'a call that names one element is no slice';
    nok $z.defined, 'the scalar after it gets nothing either';
    is-deeply @x, [1, 2, 3], 'the array has everything';
}
{
    my ($a, @b, @x, $c);
    (@x, ($a, @b), $c) = 1, 2, 3, 4, 5;
    is-deeply ($a, @b, $c, @x), (1, [2], 3, [4, 5]), 'a list of variables after the array';
}
{
    my @a = 7, 8, 9; my (@x, @y);
    (@x, @a[0, 1], @y) = 1, 2, 3, 4;
    is-deeply (@x, @y), ([3, 4], []), 'the first array has the rest, the second nothing';
}
{
    my @a = 7, 8, 9; my %x;
    (%x, @a[0, 1]) = 1, 2, (a => 3);
    is-deeply %x, {a => 3}, 'a hash takes the rest in the same way';
}
{
    my @a = 1, 2, 3;
    (@a, @a[0, 1]) = 4, 5, 6;
    is-deeply @a, [6], 'an array and a slice of itself';
}
{
    my @a = 7, 8, 9; my @x;
    (@x, @a[0, 1]) = 1..Inf;
    is-deeply @a, [1, 2, 9], 'values of an endless list';
    ok @x.is-lazy, 'whose rest stays lazy';
}
{
    my @a = 7, 8, 9; my @x;
    is-deeply ((@x, @a[0, 1]) = 1, 2, 3).raku, '([3], (1, 2))', 'the value of the assignment';
}
