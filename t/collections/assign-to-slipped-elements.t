use Test;

plan 9;

# `(|@a) = ...` assigns to the elements that `|@a` answers, one by one.
{
    my @a = 1, 2, 3;
    (|@a) = 4, 5, 6;
    is @a, [4, 5, 6], 'a slip of an array';
    (|@a[0, 1]) = 7, 8;
    is @a, [7, 8, 6], 'a slip of a slice';
    (|@a) = 1, 2, 3, 4;
    is @a, [1, 2, 3], 'a value too many is dropped';
    (slip(@a)) = 4, 5, 6;
    is @a, [4, 5, 6], 'slip(@a)';
    (@a.Slip) = 7, 8, 9;
    is @a, [7, 8, 9], '@a.Slip';
}
{
    my @a = 1, 2;
    ([,] @a) = 4, 5;
    is @a, [4, 5], 'the comma reduction of an array';
    my $x = 1;
    my $y = 2;
    ([,] $x, $y) = 5, 6;
    is "$x $y", '5 6', '... and of variables';
}
{
    my @a = 1, 2;
    my $x = 3;
    (|@a, $x) = 4, 5, 6;
    is @a, [4, 5], 'a slip before another target';
    is $x, 6, '... which takes the next value';
}
