use Test;

# A hyper assignment reads and stores each leaf in turn (#25607).
plan 9;
{
    my $x = 1;
    ($x, $x) »+=» (2..4);
    is $x, 6, 'a fixed left side reads only its share of a range';
    $x = 1;
    ($x, $x) «+=» (2, 3, 4);
    is $x, 10, 'two cycling sides revisit the live cell';
    $x = 1;
    ($x, $x) «+=« (2, 3, 4);
    is $x, 10, 'a fixed right side cycles the live cell';
}
{
    my $x = 1;
    my $l = ($x, $x);
    $l »+=» 1;
    is $x, 3, 'both positions of a stored list update the same scalar';
}
{
    my $x = 1;
    my @result = ($x, $x) »+=» 5;
    is $x, 11, 'a repeated target reads its previous write';
    is-deeply @result, [11, 11], 'the result sees both final values';
}
{
    my ($x, $y) = 1, 2;
    ($x, $y) »+=» ($y, $x);
    is-deeply [$x, $y], [3, 5], 'a right-hand cell sees the preceding store';
}
{
    my ($x, $y) = 1, 2;
    ($x, $y) »+=» $x;
    is-deeply [$x, $y], [2, 4], 'a repeated scalar operand stays live';
}
{
    my $x = 2;
    ($x, $x) »*=« (3, 4);
    is $x, 24, 'each factor applies once';
}
