use Test;

# A slice of a lazy array passed to a parameter holds the array's own element
# containers, as a slice of any other array does (#23866).

plan 9;

sub first-is-nine(@p) { @p[0] = 9; @p }
sub step-second(@p) { @p[1]++; @p }

{
    my @r = 1, 1, * + * ... *;
    is-deeply first-is-nine(@r[^3]).List, (9, 1, 2), 'a store into a slice of a sequence';
    is @r[0], 9, 'reaches the array';
    is @r[0..4], (9, 1, 2, 3, 5), 'whose other elements stay';
}
{
    my @r = lazy 1..5;
    is-deeply step-second(@r[1, 2]).List, (2, 4), 'a slice by positions';
    is @r[2], 4, 'reaches the array too';
    ok @r.is-lazy, 'which stays lazy';
}
{
    my @r = 1..Inf;
    @r[^3].map({ $_++ });
    is @r[^4], (2, 3, 4, 4), '.map over a slice of an endless array';
}
{
    my @a = 1, 2, 3;
    sub container(@p) { @p[0].VAR.^name }
    is container(@a[^2]), 'Scalar', '.VAR on an element of a slice is its container';
    is @a, (1, 2, 3), 'and changes nothing';
}
