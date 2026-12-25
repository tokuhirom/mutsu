use v6;
use Test;

# `is tighter`, `is looser` and `is equiv` place an infix right beside the
# operator they name, also beside `~`, `x` and `+`.

plan 16;

{
    sub infix:<op>($a, $b) is looser(&infix:<~>) { "[$a $b]" }
    is (1 ~ 2 op 3 ~ 4), '[12 34]', 'looser than ~: both sides concatenate first';
    is (1 x 2 op 3), '[11 3]', 'x is tighter still';
    is (1 op 2 op 3), '[[1 2] 3]', 'left associative';
    ok (1 op 2 eq '[1 2]'), 'and tighter than eq';
    my $s = 'a';
    $s ~= 1 op 2;
    is $s, 'a[1 2]', 'and than an assignment';
}
{
    sub infix:<op>($a, $b) is tighter(&infix:<~>) { "[$a $b]" }
    is (2 ~ 3 op 4), '2[3 4]', 'tighter than ~ on its right';
    is (2 op 3 ~ 4), '[2 3]4', 'tighter than ~ on its left';
}
{
    sub infix:<op>($a, $b) is tighter(&infix:<x>) { "[$a $b]" }
    is (1 op 2 x 2), '[1 2][1 2]', 'tighter than x';
}
{
    sub infix:<op>($a, $b) is looser(&infix:<x>) { "[$a $b]" }
    is (1 x 2 op 3), '[11 3]', 'looser than x on its right';
    is (1 op 2 x 2), '[1 22]', 'looser than x on its left';
    is (1 ~ 2 op 3 ~ 4), '1[2 3]4', 'but tighter than ~';
}
{
    sub infix:<op>($a, $b) is equiv(&infix:<x>) { "[$a $b]" }
    is (1 op 2 x 2), '[1 2][1 2]', 'equiv to x: from the left';
}
{
    sub infix:<op>($a, $b) is looser(&infix:<+>) { "[$a $b]" }
    is (1 + 2 op 3 + 4), '[3 7]', 'looser than +';
    is (2 op 3 + 4), '[2 7]', 'looser than + on its left';
}
{
    sub infix:<op>($a, $b) is looser(&infix:<~>) is assoc<right> { "[$a $b]" }
    is (1 op 2 ~ 3 op 4), '[1 [23 4]]', 'with an associativity';
}
{
    sub infix:<op>(*@a) is tighter(&infix:<~>) is assoc<list> { "[@a[]]" }
    is (1 ~ 2 op 3 op 4 ~ 5), '1[2 3 4]5', 'and list associative';
}
