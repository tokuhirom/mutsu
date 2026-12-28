use Test;

# `my class D` in `class D::V::K` has the name its package starts with.
plan 7;

class D::V::K {
    constant L = 5;
    enum E <P Q>;
    my class D {
        sub f(D $d) { 7 }
        method z { P, L }
        method a { f(self) }
    }
    has D $.d;
    sub k { 4 }
    method c { k() }
    method terms { L, P, E::Q }
    method inner { D.z }
    method made(--> D) { D.new }
}
is D::V::K.c, 4, 'a sub of the outer class';
is-deeply D::V::K.terms, (5, D::V::K::P, D::V::K::Q), 'its constants and enum values';
is-deeply D::V::K.inner, (D::V::K::P, 5), 'read in the inner class';
is D::V::K.made.a, 7, 'a sub of the inner class';
is D::V::K.made.^name, 'D::V::K::D', 'the name of the inner class';

class A::A { constant L = 5; my class A { constant M = 6; method z { L, M } }; method b { A.z } }
is-deeply A::A.b, (5, 6), 'the same name twice';
class B { constant L = 5; my class B { constant M = 6; method z { L, M } }; method b { B.z } }
is-deeply B.b, (5, 6), 'a class in a class of its name';
