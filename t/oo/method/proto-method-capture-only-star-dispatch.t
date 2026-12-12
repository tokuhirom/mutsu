# A `proto method m(|) {*}` is transparent when no class above its owner
# has a candidate of the name: the call takes the ordinary multi dispatch
# (and its call-site plan) instead of running the proto. These pin that the
# shortcut changes no answer: candidates, subclass candidates, a subclass
# proto's boundary, callsame and the no-match error.

use Test;
plan 9;
class A {
    multi method m(Int $x) { "A-Int" }
}
class B is A {
    proto method m(|) {*}
    multi method m(Str $x) { "B-Str" }
}
class C {
    proto method m(|) {*}
    multi method m(Int $x) { "C-Int" }
    multi method m(Str $x) { "C-Str" }
    multi method n(Int $x) { "n-Int " ~ callsame }
    multi method n(Any $x) { "n-Any" }
}
class E {
    proto method k(|) {*}
    multi method k(Int $x) { "k-Int " ~ callsame }
    multi method k(Any $x) { "k-Any" }
}
class D is C {
    multi method m(Rat $x) { "D-Rat" }
}
is C.new.m(1), 'C-Int', 'Int candidate through a capture proto';
is C.new.m('a'), 'C-Str', 'Str candidate through a capture proto';
is D.new.m(1.5), 'D-Rat', "a subclass's candidate joins the parent's proto";
is D.new.m(2), 'C-Int', "the parent's candidates still answer through the subclass";
is B.new.m('x'), 'B-Str', "a subclass proto's own candidate";
throws-like { B.new.m(1) }, X::Multi::NoMatch, "a subclass proto hides the parent's candidates";
is C.new.n(3), 'n-Int n-Any', 'callsame inside a multi without a proto';
throws-like { C.new.m(1e0) }, X::Multi::NoMatch, 'no candidate matches through a capture proto';
is E.new.k(3), 'k-Int k-Any', 'callsame inside a candidate dispatched through a capture proto';
