use Test;

# An EVAL in a method of a role knows the `multi` operators the role declares.

plan 9;

role R {
    multi infix:<ro>($a, $b) { "ro $a $b" }
    multi prefix:<§>($a) { "§ $a" }
    method infix { EVAL '1 ro 2' }
    method prefix { EVAL '§2' }
    method in-block { my &f = { EVAL '3 ro 4' }; f() }
}
class D does R { }
is D.infix, 'ro 1 2', 'through a class that does the role';
is D.prefix, '§ 2', 'a prefix operator';
is D.in-block, 'ro 3 4', 'from a block of the method';
is R.infix, 'ro 1 2', 'through the role itself';
is (5 but R).infix, 'ro 1 2', 'through a mixin';

role P[::T] {
    multi infix:<po>($a, $b) { "po $a $b" }
    method m { EVAL '1 po 2' }
}
class E does P[Int] { }
is E.m, 'po 1 2', 'a parametric role';

role Q { multi infix:<qo>($a, $b) { 'qo' } }
class F does Q { method m { EVAL '1 qo 2' } }
is (try F.m) // 'none', 'none', 'not in a method of the class that does the role';
is (try EVAL '1 ro 2') // 'none', 'none', 'not outside the role';

class C {
    multi infix:<co>($a, $b) { 'co' }
    method m { EVAL '1 co 2' }
}
class K is C { }
is K.m, 'co', 'an inherited method of a class';
