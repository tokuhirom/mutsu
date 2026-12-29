use Test;

# A Slip that a variable or an element holds spreads into the list a
# declaration assigns (#25484).

plan 16;

{
    my $s = slip(1, 2);
    my ($x, $y) = $s, 3;
    is-deeply ($x, $y), (1, 2), 'a Slip in the first item';
    my ($p, $q) = 0, $s;
    is-deeply ($p, $q), (0, 1), '... in the last one';
    my ($a, $b, $c) = $s, 3;
    is-deeply ($a, $b, $c), (1, 2, 3), '... with a target for every item';
    my ($d, $e) = ($s, 3);
    is-deeply ($d, $e), (1, 2), '... in parentheses';
}
{
    my $empty = slip();
    my ($x, $y) = $empty, 3;
    is-deeply $x, 3, 'an empty Slip gives nothing';
    is-deeply $y, Any, '... and the last target stays undefined';
}
{
    my $s = slip(1, 2);
    my $calls = 0;
    sub yes { $calls++; True }
    my ($x, $y) = yes() ?? ($s, 3) !! (4, 5);
    is-deeply ($x, $y), (1, 2), 'a Slip in a branch of a ternary';
    is $calls, 1, '... whose condition runs once';
    my ($p, $q) = !yes() ?? ($s, 3) !! (4, 5);
    is-deeply ($p, $q), (4, 5), '... and the other branch';
}
{
    my @a;
    @a[0] = slip(1, 2);
    my ($x, $y) = @a[0], 3;
    is-deeply ($x, $y), (1, 2), 'a Slip in an element';
    sub f(Any $v, Int $n) { my ($x, $y) = $n, $v; ($x, $y) }
    is-deeply f(slip(7, 8), 1), (1, 7), 'a Slip in a parameter';
}
{
    my @got;
    for slip(1, 2), 5 -> $v {
        my ($x, $y) = $v, 9;
        @got.push: ($x, $y);
    }
    is @got.elems, 3, 'in a loop';
    is-deeply @got[0], (1, 9), '... plain items stay in their places';
}
{
    my ($x, $y) = 1, 2;
    my ($p, $q) = $y, $x;
    is-deeply ($p, $q), (2, 1), 'plain variables';
    my $l = (1, 2);
    my ($m, $n) = $l, 3;
    is-deeply ($m, $n), ($(1, 2), 3), 'a List in a variable is one item';
}
{
    class Holder { has $.v; method both($o) { my ($p, $q) = $!v, $o; "$p-$q" } }
    my @holders = (^400).map: { Holder.new(v => $_ %% 200 ?? slip($_, 7) !! $_) };
    my @said = @holders.map: *.both('z');
    is-deeply @said[0, 1, 199, 200, 201], <0-7 1-z 199-z 200-7 201-z>,
        'a Slip that a method meets after many plain items';
}
