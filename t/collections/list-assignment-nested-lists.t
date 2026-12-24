use Test;

# A list among the targets of a list assignment takes one value for each of its
# elements, for an array or a hash among them too (#23813).

plan 14;

{
    my ($a, $c); my @b;
    (($a, @b), $c) = 1, 2, 3, 4;
    is-deeply [$a, @b.List, $c], [1, (2,), 3], 'an array in the nested list takes one value';
    ((@b, $a), $c) = 5, 6, 7;
    is-deeply [@b.List, $a, $c], [(5,), 6, 7], 'at its start';
    ($c, ($a, @b)) = 1, 2, 3, 4;
    is-deeply [$c, $a, @b.List], [1, 2, (3,)], 'a nested list at the end';
    ((@b,), $c) = 1, 2, 3;
    is-deeply [@b.List, $c], [(1,), 2], 'an array alone';
    ((@b,), $c) = (1, 2), 3;
    is-deeply [@b.List, $c], [(1, 2), 3], 'a list for the array';
    (($a, @b), $c) = 1..*;
    is-deeply [$a, @b.List, $c], [1, (2,), 3], 'an endless right-hand side';
}
{
    my (@b, @d); my $c;
    ((@b, @d), $c) = 1, 2, 3;
    is-deeply [@b.List, @d.List, $c], [(1,), (2,), 3], 'two arrays';
    ($c, @b) = 1, 2, 3;
    is-deeply [$c, @b.List], [1, (2, 3)], 'an array outside a list takes the rest';
}
{
    my ($a, $c); my %h;
    (($a, %h), $c) = 1, (k => 2), 3;
    is-deeply [$a, %h<k>, $c], [1, 2, 3], 'a hash';
}
{
    my ($a, $c, @i); my @b = 1, 2, 3; my @e;
    @i = 0, 1;
    (($a, @e), @b[@i], $c) = 1, 2, 3, 4, 5;
    is-deeply [$a, @e.List, @b.List, $c], [1, (2,), (3, 4, 3), 5], 'beside a slice';
}
{
    my ($a, $c); my @b = 1, 2;
    (($a, @b), $c) = @b, 3, 4;
    is-deeply $a, [3], 'an array on both sides is assigned itself';
    is-deeply [@b.List, $c], [(3,), 4], 'with its new value';
}
{
    my ($a, $c); my @b;
    ok ((($a, @b), $c) = 1, 2, 3)[0][1] =:= @b, 'the value holds the array itself';
    is (((($a, @b), $c) = 1, 2, 3)).elems, 2, 'in a list of its own';
}
