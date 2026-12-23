use lib 't/lib';
use Test;

plan 18;

# An operator that takes only instances of a user class leaves the numeric
# fast tiers on; one that two plain values can reach turns them off. Each
# routine below runs hot before and after the operator is declared or used.

class Vec { has $.x; has $.y }
multi sub infix:<+>(Vec $a, Vec $b) { Vec.new(x => $a.x + $b.x, y => $a.y + $b.y) }
multi sub infix:<*>(Vec:D $a, Numeric $n) { Vec.new(x => $a.x * $n, y => $a.y * $n) }
multi sub infix:<*>(Numeric $n, Vec:D $a) { $a * $n }
multi sub infix:<==>(Vec $a, Vec $b) { $a.x == $b.x && $a.y == $b.y }
multi sub infix:<~>(Vec $a, Str $s) { "<{$a.x},{$a.y}>" ~ $s }

sub sum-to($n) { my $s = 0; loop (my $i = 0; $i < $n; $i = $i + 1) { $s = $s + $i * 2 }; $s }
is sum-to(5000), 24995000, 'a numeric loop beside an operator on instances';

sub add($a, $b) { $a + $b }
my $acc = 0;
$acc = add($acc, $_) for ^1000;
is $acc, 499500, 'a hot routine adds plain numbers';
my $v = Vec.new(x => 0, y => 0);
$v = add($v, Vec.new(x => 1, y => $_)) for ^300;
is "{$v.x} {$v.y}", '300 44850', 'the same routine adds instances with the user candidate';
is add(1, 2.5), 3.5, 'and mixed numbers again';

class Path {
    has $.at;
    method moved($by) { $!at + $by }
    method scaled($k) { $!at * $k }
}
is (^500).map({ Path.new(at => $_).moved(1) }).sum, 125250, 'a hot method on plain numbers';
my $moved = Path.new(at => Vec.new(x => 1, y => 2)).moved(Vec.new(x => 3, y => 4));
is "{$moved.x} {$moved.y}", '4 6', 'the hot method on instances';
is Path.new(at => 3).scaled(Vec.new(x => 1, y => 2)).y, 6, 'a number and an instance';
is (Vec.new(x => 1, y => 2) ~ "!"), '<1,2>!', 'string concatenation with an instance';
ok Vec.new(x => 1, y => 2) == Vec.new(x => 1, y => 2), 'comparison of instances';

# A subset accepts plain values: it is not a class.
{
    subset Small of Int where * < 3;
    multi sub infix:<->(Small $a, Small $b) { "small" }
    sub less($a, $b) { $a - $b }
    less(10, $_) for ^400;
    is less(10, 4), 6, 'operands outside the subset use the core operator';
    is less(2, 1), 'small', 'operands inside the subset use the candidate';
}

# An untyped operator declared after the tiers warmed up.
{
    sub power($a, $b) { $a ** $b }
    my $t = 0;
    $t = $t + power(2, $_ % 5) for ^400;
    is $t, 2480, 'the core operator before';
    my $r = EVAL q[
        sub infix:<**>($a, $b) { "pow" }
        my @r;
        @r.push(2 ** 3) for ^400;
        @r.unique.join
    ];
    is $r, 'pow', 'a shadowing operator takes plain numbers';
}

# The same from a module, which registers its routines before its types.
{
    use InfixKinds;
    sub ops($a, $b) { ($a + $b, $a - $b, $a * $b) }
    ops(10, $_) for ^400;
    is ops(10, 4).join(' '), '14 6 40', 'imported operators leave plain numbers alone';
    is ops(2, 1)[1], 'small', 'an imported operator on a subset takes plain numbers';
    is (InfixKinds::Vec.new(x => 1) + InfixKinds::Vec.new(x => 2)).x, 3, 'an imported operator on a class';
    class Label does InfixKinds::Tagged { }
    is Label.new * Label.new, 'tagged', 'an imported operator on a role';
    is 4 * 5, 20, 'and plain numbers beside it';
}
