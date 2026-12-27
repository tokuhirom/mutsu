use Test;

# `|$list[1..3]` and `($list[0], $list[2])` of an immutable List, whose
# elements are plain values, next to the shapes that keep the general read.

plan 27;

sub args(*@a) { @a.raku }
sub three($a, $b, $c) { "$a/$b/$c" }

my $l = (10, 20, 30, 40, 50);
is three(|$l[1..3]), '20/30/40', 'a span of a List';
is three(|$l[1..^4]), '20/30/40', 'an exclusive one';
is args(|$l[3..6]), '[40, 50, Nil, Nil]', 'past the end';
is args(|$l[7..8]), '[Nil, Nil]', 'all of it past the end';
is args(|$l[2..1]), '[]', 'an empty Range';
is args(|$l[2..2]), '[30]', 'one element';
is args(|$l[0..*]), '[10, 20, 30, 40, 50]', 'an endless Range';
is args(|$l[1..*-2]), '[20, 30, 40]', 'one from the end';
is args(|$l[1, 3]), '[20, 40]', 'a list of indices';
is args(|(1, Nil, 3)[0..2]), args(|(1, Nil, 3)), 'a Nil among them';
is args(|((1, 2), (3, 4), 5)[0..1]), '[1, 2, 3, 4]', 'nested Lists';
is args(|(a => 1, b => 2, 3)[0..1]), '[:a(1), :b(2)]', 'Pairs stay positional';
{
    my ($x, $y) = 1, 2;
    my $v = ($x, $y, 3);
    sub up(*@a is raw) { @a[0]++ }
    up(|$v[0..1]);
    is $x, 2, 'the elements of a List of variables are the variables';
}
{
    my @a = 10, 20, 30, 40;
    sub bump($p is rw, $q) { $p += $q }
    bump(|@a[1..2]);
    is @a.join(' '), '10 50 30 40', 'an Array gives its containers';
    is three(|@a[1..3]), '50/30/40', 'and its values';
}
{
    my @g = lazy gather { take $_ for 1..5 };
    is args(|@g[1..2]), '[2, 3]', 'a lazy source';
}
is $l[1..3].^name, 'List', 'the type of a slice';
is ($l[0], $l[4], $l[2]).join(' '), '10 50 30', 'elements in a List';
is-deeply ($l[0], $l[9]), (10, Nil), 'one that is missing';
{ my $i = -1; dies-ok { ($l[0], $l[$i])[1].Str }, 'a negative index' }
{
    my ($x, $y) = 1, 2;
    my $v = ($x, $y);
    my $w := ($v[1], $v[0]);
    $x = 7;
    is $w.join(' '), '2 7', 'variables stay variables';
    dies-ok { my $p := $l[0]; $p = 5 }, 'an element of a List cannot be assigned';
}
is (^40).map({ ($l[$_ % 5], $l[0]).sum }).sum, 1600, 'in a loop';
is (^40).map({ three(|$l[($_ % 3)..($_ % 3 + 2)]) }).tail, '10/20/30', 'spans in a loop';
{
    class Pos { method AT-POS($i) { "at $i" }; method elems { 4 } }
    my $p = Pos.new;
    is ($p[0], $p[2]).join(' '), 'at 0 at 2', 'an object of its own';
}
is-deeply (reduce -> $A, $j { ($A[2], $A[0] + $j, $A[1]) }, (1, 2, 3), |^6), (reduce { ($^a[2], $^a[0] + $^b, $^a[1]) }, (1, 2, 3), |^6), 'a reduce over Lists';
{
    my Int @t = 1, 2, 3;
    is args(|@t[0..1]), '[1, 2]', 'a typed Array';
}
