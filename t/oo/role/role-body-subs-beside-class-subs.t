use Test;

# A role reached through another role calls the subs of its own body, not the
# class's of the same name, and they see the role's arguments.

plan 17;

role R { sub h($n) { "role" }; method m { h(1) } }
role Q does R { }
class A does Q { sub h($n) { "class" }; method n { h(1) } }
is A.m, "role", 'the method of the role';
is A.n, "class", 'the method of the class';
class C { also does Q; sub h($n) { "C" }; method n { h(1) } }
is A.m ~ C.m, "rolerole", 'a role composed in the body';
is C.n, "C", '... beside the class';
role S does Q { sub h($n) { "S" }; method s { h(1) } }
class E does S { sub h($n) { "E" }; method n { h(1) } }
is (E.m, E.s, E.n), <role S E>, 'three bodies with a sub of one name';

role W[$k] { sub put($v) { $v ~ $k }; method w($v) { put($v) }; method c { &put } }
role V does W['x'] { }
class D does V { }
class F does W['y'] { }
class G does V { sub put($v) { "G$v" }; method own { put(2) } }
class H is D { }
is D.new.w(1), "1x", 'an argument given by the role between (#25792)';
is F.new.w(1), "1y", '... and one given by the class';
is G.w(1), "1x", '... beside a sub of the class';
is G.own, "G2", '... which its own methods call';
is H.w(3), "3x", 'in a subclass';
is D.c()(4) ~ F.c()(4), "4x4y", 'the sub as a value';
is (5 but V).w(1), "1x", 'mixed into a value';

role Y1[$k] { sub s1($v) { "$v$k" }; method y1 { s1(1) } }
role Y2[$k] does Y1["a"] { sub s2($v) { "$v$k" }; method y2 { s2(2) } }
class Y3 does Y2["b"] { }
class Y4 does Y2["c"] { }
is Y3.y1 ~ Y3.y2 ~ Y4.y1 ~ Y4.y2, "1a2b1a2c", 'two roles with a parameter of one name';

role CB[&f] { sub ap($x) { f($x) }; method a($x) { ap($x) } }
role CC does CB[{ $_ * 3 }] { }
class CD does CC { }
is CD.a(4), 12, 'a code argument';

role U1[$k] { my $n = 0; sub up($i) { $n += $i; "$n$k" }; method u { up(1) } }
role U2 does U1["q"] { }
class U3 does U2 { }
class U4 does U2 { }
is (U3.u, U3.u, U4.u), <1q 2q 1q>, 'with a variable of the body';

role T1[::T, $n = 2] { sub mk($a) { T ~~ $a ?? $n !! "no" }; method t($a) { mk($a) } }
role T2 does T1[Int, 7] { }
class X1 does T2 { }
is X1.t(Int), 7, 'a type argument';
is X1.t(Str), "no", '... that does not match';
