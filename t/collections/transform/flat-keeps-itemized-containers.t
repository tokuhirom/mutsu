use Test;

# `flat` leaves an itemized list whole, and hands on the container it sits in.
plan 11;

{
    my @a = [1], 2;
    $_ = 5 for flat @a[0], @a[1];
    is-deeply @a, [5, 5], 'a loop over flat writes elements that hold an Array';
}
{
    my @a = [], 2;
    for flat(@a[0], @a[1]) -> $x is rw { $x = 4 }
    is-deeply @a, [4, 4], 'a parameter that is rw binds them';
}
{
    my %h = a => [1, 2];
    $_ = 5 for flat %h.values;
    is-deeply %h<a>, 5, 'a hash value that holds an Array';
}
{
    my @a = [], 2;
    my @b := (flat @a[0], @a[1]).List;
    @b[0] = 4;
    is-deeply @a, [4, 2], 'the List of a flat has the same containers';
}
{
    my $x = [1, 2];
    $_ = 5 for flat $x, 1 xx 0;
    is-deeply $x, 5, 'a scalar that holds an Array';
}
{
    my @a = [1, 2], 3;
    is (flat @a[0], @a[1]).raku, '($[1, 2], 3).Seq', '.raku shows the itemized Array';
    is (flat @a[0], 4).join('|'), '1 2|4', 'join reads the value';
    is (flat @a[0], 4).elems, 2, 'it counts as one element';
    my @b = flat @a[0], 5;
    @b[0] = 'n';
    is-deeply @a[0], [1, 2], 'an assigned copy has containers of its own';
}
{
    my @a = 1, 2;
    my @b = 3, 4;
    is (flat @a, @b, $(5, 6)).elems, 5, 'lists that are not itemized are still flattened';
    $_++ for flat @a, @b;
    is-deeply (@a, @b), ([2, 3], [4, 5]), 'and their elements are writable';
}
