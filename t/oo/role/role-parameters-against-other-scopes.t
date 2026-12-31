use Test;

# A role's method reads its role's parameters, whatever the calling class, or
# the class that composes the role, calls by the same name.

plan 24;

role R[$k] {
    method h { $k }
    method b { (1..2).map({ $k }).join }
    method s { $k + 1 }
}
class D does R[6] { }
class Child is D { }
class C {
    my $k = 9;
    method d { D.new.h }
    method e { D.new.b }
    method f($o) { $o.h }
    method s { D.new.s }
    method own { $k }
    method child { Child.new.h }
    method mix { (5 but R[4]).h }
    method in-block { (1..2).map({ D.new.h }).join }
}
is C.new.d, 6, 'the variable of the calling class is another one';
is C.new.e, 66, 'in a block of the method';
is C.new.f(D.new), 6, 'on an object that is passed in';
is C.new.s, 7, 'in an expression';
is C.new.child, 6, 'an inherited method';
is C.new.mix, 4, 'a role mixed into a value';
is C.new.in-block, 66, 'called from a block';
is C.new.own, 9, 'the class still reads its own';
{
    my %seen;
    for ^400 { %seen{C.new.d ~ C.new.own}++ }
    is-deeply %seen, %('69' => 400), 'the same when the methods are hot';
}

package P {
    my $v = 'v';
    sub hp { 'P' }
    our sub made {
        my role L[$k] { method h { $k ~ hp() ~ $v } }
        my class LC does L[2] { }
        LC.new
    }
    our sub ran { made().h }
}
class Q { my $k = 9; my $v = 'bad'; sub hp { 'bad' }; method d { P::made().h ~ P::ran() } }
is Q.new.d, '2Pv2Pv', 'a role of a routine keeps the names around it';

role M[$k] {
    multi method h($x where * == $k) { "r" }
    multi method h($x) { "o" }
    method o($x where * == $k) { "only" }
}
class MC does M[5] { my $k = 9; method own { $k } }
class MD is MC { my $k = 7 }
is MC.new.h(5) ~ MC.new.h(9), 'ro', 'the where of a multi candidate';
is MD.new.h(5) ~ MD.new.h(9) ~ MD.new.h(7), 'roo', 'of an inherited one';
is MC.new.o(5), 'only', 'the where of an only method';
dies-ok { MC.new.o(9) }, 'which refuses the value of the class';
is MC.new.own, 9, 'the class reads its own';

role K[$k] { method m { $k }; method b { { $k }() }; has $.at = $k }
class KC does K[5] { constant $k = 9; method c { $k } }
class KM does K[5] { my constant $k = 7; method c { $k } }
class KO does K[5] { our constant $k = 6; method c { $k } }
is KC.new.m ~ KC.new.b ~ KC.new.at, 555, 'a constant of the class';
is KC.new.c, 9, 'which the class reads';
is KM.new.m ~ KM.new.b ~ KM.new.at ~ KM.new.c, 5557, 'a `my constant`';
is KO.new.m ~ KO.new.b ~ KO.new.at ~ KO.new.c, 5556, 'an `our constant`';
is $KC::k ~ $KO::k, 96, 'from outside';

dies-ok { my $r = do { my Int $x where * > 3 = 2 } }, 'the where of a declaration that ends a do block';
dies-ok { my $r = do if 1 { my $x where * > 3 = 2 } }, 'or a branch';
is do { my Int $x where * > 3 = 5 }, 5, 'a value it accepts';
is (do { my $x where { $_ ~~ Str } = "a" }), 'a', 'with a block';
