use Test;

# A `proto method` of a class starts a candidate set of its own, for a call
# that names the class too.

plan 10;

class A { multi method m(Int $x) { 'A' } }
class B is A {
    proto method m(|) {*}
    multi method m($x) { 'B' }
}
class C is B { multi method m(Int $x) { 'C' } }

is B.new.B::m(1), 'B', 'an object';
is B.B::m(1), 'B', 'a type object';
is B.new.A::m(1), 'A', 'the parent, by its name';
is C.new.B::m(1), 'B', 'an object of a child class';
is C.new.C::m(1), 'C', 'a child class under the proto';
is C.new.C::m('a'), 'B', '... which shares the candidates';

class D is A {
    proto method m(|) {*}
    multi method m(Str $x) { 'D' }
}
is D.new.D::m('a'), 'D', 'a candidate takes the call';
dies-ok { D.new.D::m(1) }, 'the candidate of the parent does not';

class E is A {
    proto method m(|) {*}
    multi method m($x) { 'E' ~ callsame }
}
is E.new.E::m(1), 'EA', 'callsame goes on to the parent';

B.^lookup('m').wrap(method (|c) { 'w' ~ callsame });
is B.new.B::m(1), 'wB', 'a wrapped dispatcher';
