use v6;
use Test;

plan 25;

# An item assignment is tighter than X, Z, ... and minmax: only the first
# operand is assigned.
{
    my $b;
    is-deeply ($b = 1 X 2, 3).List, ((1, 2), (1, 3)), '($b = 1 X 2, 3)';
    is-deeply $b, 1, '... assigns 1';
}
{
    my $b;
    sub f(@a) { @a.elems }
    is f($b = 1 X 2, 3), 2, 'as an argument';
    is-deeply $b, 1, '... assigns 1';
}
{
    my $b = 1;
    is-deeply ($b += 1 X 5).List, ((2, 5),), '($b += 1 X 5)';
    is-deeply $b, 2, '... adds 1';
    my $c;
    is-deeply ($c //= 1 Z 2).List, ((1, 2),), '($c //= 1 Z 2)';
    is-deeply $c, 1, '... assigns 1';
}
{
    my $b;
    my @r = $b = 1 X 2, 3;
    is-deeply @r, [(1, 2), (1, 3)], 'my @r = $b = 1 X 2, 3';
    is-deeply $b, 1, '... assigns 1';
    @r = $b = 4 X 5, 6;
    is-deeply @r, [(4, 5), (4, 6)], '@r = $b = 4 X 5, 6';
    is-deeply $b, 4, '... assigns 4';
    @r = $b += 1 X 2;
    is-deeply @r, [(5, 2),], '@r = $b += 1 X 2';
    is-deeply $b, 5, '... adds 1';
}
{
    my $b;
    my @r = $b = 1 ... 3;
    is-deeply @r, [1, 2, 3], 'my @r = $b = 1 ... 3';
    is-deeply $b, 1, '... assigns 1';
}
{
    my $b;
    my @r = $b = 1, 2 X 3;
    is-deeply @r, [(1, 3), (2, 3)], 'the comma list is the left operand';
    is-deeply $b, 1, '... whose first item is assigned';
}
{
    my $b;
    my %h = $b = 1 Z=> 2;
    is-deeply %h, %(1 => 2), 'my %h = $b = 1 Z=> 2';
    is-deeply $b, 1, '... assigns 1';
}
{
    my $b;
    my @r = $b = 5 minmax 2;
    is-deeply @r, [2, 3, 4, 5], 'minmax';
    is-deeply $b, 5, '... assigns 5';
}
{
    my (@a, @b);
    @a = @b = 1 X 2, 3;
    is-deeply @b, [(1, 2), (1, 3)], 'a list assignment takes the whole list';
    is-deeply @a, @b, '... and so does the outer one';
}
{
    my $b;
    my @r = $b = 1, 2, 3;
    is-deeply @r, [1, 2, 3], 'without a list infix';
}
