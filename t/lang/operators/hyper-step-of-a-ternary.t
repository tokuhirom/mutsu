use v6;
use Test;

# `(cond ?? A !! B)>>++` steps the elements of the branch it chooses.

plan 9;

{
    my @a = 1, 2, 3;
    (1 ?? @a[0, 1] !! 3)>>++;
    is-deeply @a, [2, 3, 3], 'a slice';
}
{
    my @a = 1, 2, 3;
    my @b = 5, 6;
    (0 ?? @a[0, 1] !! @b)>>--;
    is-deeply (@a, @b), ([1, 2, 3], [4, 5]), 'the other branch';
}
{
    my @a = 1, 2, 3;
    my %h = a => 1;
    (0 ?? @a !! (0 ?? 1 !! %h<a b>))»++;
    is-deeply (@a, %h), ([1, 2, 3], { a => 2, b => 1 }), 'nested, with a missing element';
}
{
    my @a = 1, 2, 3;
    my $x = (1 ?? @a[0, 1] !! 3)>>++;
    is-deeply $x.List, (1, 2), 'the old values are the answer';
    is-deeply @a, [2, 3, 3], 'and the elements are stepped';
}
{
    my @a = 1, 2, 3;
    my $n = 0;
    ($n++ ?? @a !! @a[2,])>>++;
    is-deeply (@a, $n), ([1, 2, 4], 1), 'the condition runs once';
}
{
    my $h = 4;
    dies-ok { (1 ?? $h !! 3)>>++ }, 'a single Int is refused, as `$h>>++` is';
    my @a = 1, 2;
    (1 ?? @a !! 3)>>++;
    is-deeply @a, [2, 3], 'a whole array';
    dies-ok { (0 ?? @a !! 3)>>++ }, 'a literal is refused';
}
