use Test;

# Blocks that read their implicit `$_` and declare variables (#17497).

plan 38;

{
    my $k = 3;
    my &f = { my $y = $_ * 2; $y + $k };
    is f(1), 5, 'a my over the topic';
    is f(2), 7, 'and again';
    $k = 10;
    is f(2), 14, 'a captured variable that changed';
    is (1, 2).map(&f).join(','), '12,14', 'in .map';
    is (1, 2, 3).max({ my $y = $_ % 3; $y + $k }), 2, 'in .max';
    is (3, 1, 2).min({ my $y = -$_; $y }), 3, 'in .min';
    is (1, 2, 3, 4).unique(as => { my $y = $_ % 2; $y }).join(','), '1,2', 'in .unique';
    is (1, 2, 3).classify({ my $y = $_ % 2; $y ?? 'odd' !! 'even' })<odd>.join(','), '1,3', 'in .classify';
    is (1, 2, 3).first({ my $y = $_ * 2; $y > 3 }), 2, 'in .first';
    is (3, 1, 2).sort({ my $y = -$_; $y }).join(','), '3,2,1', 'in .sort';
}
{
    my &f = { my $a = $_; my $b = $a + 1; my $c = $b * $_; "$a $b $c" };
    is f(2), '2 3 6', 'several variables, the topic read last';
    is f(5), '5 6 30', 'and again';
    my &g = { my $s = 0; $s += $_; $s++; $s };
    is g(4), 5, 'stores into the variable';
    is g(4), 5, 'which is fresh every call';
    my &h = { my $x = $_; $x = $x * 2 if $_ > 2; $x };
    is h(3), 6, 'a condition on the topic';
    is h(1), 1, 'that fails';
}
{
    my $v = 7;
    my &f = { my $y = $_; $y = 0; $y };
    is f($v), 0, 'a store into a copy';
    is $v, 7, 'leaves the argument alone';
    my &g = { my $y = $_ };
    is g($v), 7, 'a block that ends in the declaration';
    my $c := f($v);
    $c = "s";
    is $c, 's', 'its container is untyped';
    is f(1), 0, 'and is its own';
}
{
    my &f = { my $n = .chars; $n + $_.uc.chars };
    is f("abc"), 6, 'method calls on the topic';
    is f("ab"), 4, 'and again';
    is <a bbb cc>.max({ my $n = .chars; $n }), 'bbb', 'in .max';
    my &g = { my $p = $_; $p.key ~ .value };
    is g((a => 1)), 'a1', 'a Pair';
    is (b => 2, a => 1).max({ my $x = .value; $x }).key, 'b', 'Pairs in .max';
}
{
    $_ = 'outer';
    my $y = 'mine';
    my &f = { my $y = $_; $y };
    is f(1), 1, 'variables of the same names';
    is "$_ $y", 'outer mine', "are not the caller's";
    is f(), 'outer', 'without an argument the topic is the outer one';
    my &r = { my $n = $_ - 1; $n > 0 ?? $n + r($n) !! 0 };
    is r(4), 6, 'a block that calls itself';
}
{
    class P { has $.v; method twice { $!v * 2 } }
    my &f = { my $t = .twice; $t + 1 };
    is f(P.new(v => 4)), 9, 'a user method';
    is (P.new(v => 1), P.new(v => 5)).max({ my $t = .twice; $t }).v, 5, 'in .max';
    my &d = { my $x = $_; die "bad $x" if $x > 2; $x };
    is d(1), 1, 'a block that may die';
    is (try d(3)) // $!.message, 'bad 3', 'dying';
}
{
    my &f = { my $s = 0; $s += $_ for @$_; $s };
    is f([1, 2, 3]), 6, 'a loop with a topic of its own';
    my &g = -> @l { my $s = 0; for @l { $s += $_ }; $s };
    is g([1, 2, 3]), 6, 'in a pointy block';
    my &h = { my $s = $_; { $s += $_ } given 5; "$s $_" };
    is h(1), '6 1', 'a given with a topic of its own';
    my &w = { my $n = 0; while $n < $_ { $n++ }; $n };
    is w(3), 3, 'a loop up to the topic';
}
