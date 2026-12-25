use Test;

# `$(5; $a) = 2` assigns to what the last statement names (#24144). This file
# passes under both mutsu and raku.

plan 5;

my $ran = 0;
{
    my $a = 1;
    $($ran++; $a) = 2;
    is $a, 2, 'a scalar';
    is $ran, 1, 'the statement before it runs once';
}
{
    my @a = 1, 2;
    $($ran++; @a[0]) = 3;
    is-deeply @a, [3, 2], 'an element';
}
{
    my $a;
    my $b = ($($ran++; $a) = 2);
    is-deeply ($a, $b), (2, 2), 'inside an expression';
}
{
    my @a;
    @($ran++; @a) = 2, 3;
    is-deeply @a, [2, 3], 'the list form';
}
