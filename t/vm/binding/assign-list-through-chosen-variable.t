use v6;
use Test;

plan 13;

# (COND ?? $a !! $b) = LIST as the source of another assignment.

{
    my $s; my $r;
    my @q = (1 ?? $s !! $r) = 5, 6;
    is-deeply $s, (5, 6), 'the chosen variable holds the list';
    is-deeply @q, [(5, 6),], '... and the declared Array holds it as one element';
    is-deeply $r, Any, '... the other variable is untouched';
}
{
    my $s; my $r; my @a = 1, 2;
    @a[1] = (1 ?? $s !! $r) = 5, 6;
    is-deeply $s, (5, 6), 'the source of an element assignment';
    is-deeply @a, [1, $(5, 6)], '... stores the list there too';
}
{
    my $s; my $r; my %h;
    %h<a> = (0 ?? $s !! $r) = 5, 6;
    is-deeply $r, (5, 6), 'the source of a hash element';
    is-deeply %h<a>, $(5, 6), '... which holds the list';
}
{
    my @b;
    my @q = (1 ?? @b !! 0) = 5, 6;
    is-deeply @b, [5, 6], 'an Array is assigned the elements';
    is-deeply @q, [5, 6], '... and so is the outer one';
}
{
    my $s;
    my @q = (do { $s }) = 5, 6;
    is-deeply $s, (5, 6), 'what a block answers';
    is-deeply @q, [(5, 6),], '... in an Array';
}
{
    my $s; my $r;
    (1 ?? $s !! $r) = 5, 6 if True;
    is-deeply $s, (5, 6), 'with a statement modifier';
    my $q = (1 ?? $s !! $r) = 7;
    is-deeply ($s, $q), (7, 7), 'one value';
}
