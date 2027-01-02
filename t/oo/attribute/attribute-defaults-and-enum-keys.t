use Test; use lib $?FILE.IO.parent(3).child('lib'); use MONKEY-SEE-NO-EVAL;
# Where a constant and an enum key have one name, the nearest answers.
use ConstantsBesideEnums;
plan 27;

for 1..2 -> $round {
    my $r = (class :: does ConstantsBesideEnums::Own::R { });
    is +$r.made, 87, "a regex in a role's method: the enum of the package ($round)";
    is +ConstantsBesideEnums::Own::M.new.made, 87, "a regex in a default ($round)";
    is +ConstantsBesideEnums::Own::made(), 87, "a regex in a sub ($round)";
    is ConstantsBesideEnums::Own::In::made(), 42, "a term inside the enum's package ($round)";
    is ConstantsBesideEnums::Own::In::M.new.made, 42, "in a default ($round)";
    my $s = ConstantsBesideEnums::Sigilless::M.new;
    is $s.started, 58, "a sigilless variable in a default ($round)";
}

# The value a default names is the one of its scope wherever `.new` runs.
{
    my $mk;
    {
        constant L = [4];
        class C { has $.plain = L; has $.elems = L.elems; has $.nested = (-> { L })(); has $.evaluated = EVAL("L") }
        $mk = { C.new };
    }
    constant L = [9, 9, 9];
    sub all($c) { ($c.plain, $c.elems, $c.nested, $c.evaluated).raku }
    my $want = ([4], 1, [4], [4]).raku;
    is all($mk()), $want, 'made in the scope of the constant';
    is all(C.new), $want, 'in one with a constant of the name';
    { my \L = 5; is all(C.new), $want, 'beside a sigilless variable' }
    { enum F (L => 7); is all(C.new), $want, 'beside an enum' }
    { my class L { }; is all(C.new), $want, 'beside a class' }
    { my sub L { 8 }; is all(C.new), $want, 'beside a sub' }
    sub f(\L) { all(C.new) }
    is f(3), $want, 'in a sub with a parameter of the name';
    is EVAL('my constant L = 1; all(C.new)'), $want, 'in an EVAL';
}
{
    constant N = {a => 4};
    class D { has $.plain = N; has $.keys = N.keys.join }
    is (D.new.plain<a>, D.new.keys), (4, 'a'), 'nothing of the name around';
    D.new for ^300;
    is (D.new.plain<a>, D.new.keys), (4, 'a'), 'after many';
    my @d = (^3).map({ D.new.keys });
    is @d.join, 'aaa', 'from a closure';
    my $d = D.new(plain => 1);
    is ($d.plain, $d.keys), (1, 'a'), 'with an argument';
}
{
    constant I = 5;
    class S { has $.outer = EVAL("I + 1"); has $.own = EVAL("constant I = 8; I") }
    { constant I = 6; is (S.new.outer, S.new.own), (6, 8), 'an EVAL that declares the name' }
    my @o = do for 1..2 -> \V { my class P { has $.e = EVAL("V"); has $.f = EVAL(q[-> { V }]) }; P.new };
    is @o.map({ .e, .f.() }), ((1, 1), (2, 2)), 'an EVAL that names a loop variable';
    sub g(\V) { my class Q { has $.e = EVAL("V") }; Q.new }
    is (g(3).e, g(4).e), (3, 4), 'one that names a parameter';
}
