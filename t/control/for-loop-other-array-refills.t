# A `for @a` loop keeps the elements it started with when `@a` is assigned,
# whatever other arrays the body assigns.
use Test;

plan 9;

{
    my @a = 1, 2, 3; my @b; my @seen;
    for @a { @b = $_, $_; @a = 9, 9, 9 if $_ == 1; @b = 0, 0; @seen.push: $_ }
    is-deeply @seen, [1, 2, 3], 'other arrays are assigned before and after';
    is-deeply @a, [9, 9, 9], 'the array has its new contents';
}
{
    my @a = 1, 2; my @b = 3, 4; my @seen;
    for @a -> $x { for @b -> $y { @seen.push: "$x$y"; @b = 7, 8 if $y == 3; @a = 5, 6 if $x == 1 } }
    is-deeply @seen, ['13', '14', '27', '28'], 'nested loops over both';
}
{
    my @a = 1, 2, 3; my @seen;
    for @a { @seen.push: $_; @a = @a.map(* + 10) }
    is-deeply @seen, [1, 2, 3], 'assigned on every iteration';
    is-deeply @a, [31, 32, 33], 'three times';
}
{
    my @a = 1, 2, 3; my @seen;
    @a.map({ @seen.push: $_; @a = 0, 0, 0; $_ }).eager;
    is-deeply @seen, [1, 2, 3], '.map over the array';
}
{
    my $alive = 0;
    class Tracked { submethod TWEAK { $alive++ }; submethod DESTROY { $alive-- } }
    my @outer = ^3; my @tmp; my $n = 0;
    for @outer { for ^200 { @tmp = $_, $_ + 1; $n += @tmp[1] } }
    is $n, 60300, 'many assignments to another array inside a loop';
}
{
    my @a = 1, 2, 3; my @seen;
    sub inner(@x) { my @y = @x; @y = 0, 0; @x = 4, 5, 6; }
    for @a { inner(@a) if $_ == 1; @seen.push: $_ }
    is-deeply @seen, [1, 2, 3], 'assigned through a parameter';
    is-deeply @a, [4, 5, 6], 'and changed';
}
