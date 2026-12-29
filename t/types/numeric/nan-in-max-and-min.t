use Test;

# `$a max $b` of two Nums keeps the left one beside a NaN; three or more
# operands are a list, where NaN comes last (#25385).

plan 24;

my ($n, $x, $t) = 5e0, NaN, 3e0;
is $n max $x, 5, "5 max NaN";
is $x max $n, NaN, "NaN max 5";
is $n min $x, 5, "5 min NaN";
is $x min $n, NaN, "NaN min 5";
is infix:<max>($n, $x), 5, "called as a routine";
is ([max] $n, $x), 5, "reduced";
is-deeply (($n, $x) »max« ($x, $n)).map(~*).List, ("5", "NaN"), "hyper";
{
    my $largest = -Inf;
    $largest max= $_ for $n, $x, 1e0;
    is $largest, 5, "max=";
}
is 5 max $x, NaN, "an Int and a Num go by cmp";
is $x min 5, 5, "... also with min";

is ($n max $x max $t), NaN, "a list of three, max";
is ($x min $n min $t), 3, "a list of three, min";
is max($n, $x), NaN, "the routine max takes a list";
is min($x, $n), 5, "the routine min takes a list";
is ($n, $x).max, NaN, ".max";

is ([\max] $n, $x, $t).join(" "), "5 5 NaN", "the prefixes with max";
is ([\min] $x, $n, $t).join(" "), "NaN NaN 3", "the prefixes with min";
is ($n, $x, $t).produce(&infix:<max>).join(" "), "5 5 NaN", ".produce";
is ($n, $x).reduce(&infix:<max>), 5, ".reduce of two";
is ($n, $x, $t).reduce(&infix:<max>), NaN, ".reduce of three";
is-deeply ([\max] 2, 2e0, 2.0), (2, 2e0, 2).Seq, "equal values: the last of two, the first of three";
is-deeply (2, 2e0, 2.0).reduce(&infix:<max>), 2, "... with .reduce";

sub hot($a, $b) { $a max $b }
sub native(num $a, num $b) { $a min $b }
my ($hot, $native);
for ^3000 { $hot = hot(5e0, NaN); $native = native(NaN, 5e0) }
is $hot, 5, "in a hot routine";
is $native, NaN, "in a hot routine with native parameters";
