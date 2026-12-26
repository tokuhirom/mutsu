use Test;

plan 9;

# A slice kept in a `$` variable holds the containers of the elements it
# names, however the slice is written.
{
    my @a = 1, 2, 3;
    my $r = (@a[0, 1]);
    @a[0] = 9;
    is $r, (9, 2), 'a slice in parentheses';
}
{
    my @a = 1, 2, 3;
    my $r = do { @a[0, 1] };
    @a[0] = 9;
    is $r, (9, 2), 'the last value of a do block';
    $r[1] = 8;
    is @a, [9, 8, 3], '... written through';
}
{
    my @a = 1, 2, 3;
    my $r = do if 1 { @a[0, 1] };
    @a[0] = 9;
    is $r, (9, 2), 'the last value of a do if';
}
{
    my %h = a => 1;
    my $r = do { %h<a b> };
    %h<a> = 9;
    is $r[0], 9, 'a hash slice';
}
{
    my @a = 1, 2, 3;
    my $r = 1 ?? @a[0, 1] !! 0;
    @a[0] = 9;
    is $r, (9, 2), 'a branch of a ternary';
}
{
    my @a = 1, 2, 3;
    my @r = do { @a[0, 1] };
    @a[0] = 9;
    is @r, [1, 2], 'an array takes the values';
}
{
    my @a = 1, 2, 3;
    do { @a[0, 1] }.map({ $_++ }).eager;
    is @a, [2, 3, 3], 'a method on the block';
}
{
    my @a = 1, 2, 3;
    $_++ for do { @a[0, 1] };
    is @a, [2, 3, 3], 'a loop over the block';
}
