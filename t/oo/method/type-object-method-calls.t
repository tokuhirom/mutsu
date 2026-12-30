use Test;

# A method call on a type object is answered from its call site's record after
# the first calls. Each case calls one site many times and collects the
# distinct answers, so a stale record shows up as an extra or a wrong answer.

plan 38;

sub each-of(&code, $n = 40) { (^$n).map({ code($_) }).unique.join(' ') }

class P {
    method m() { 'm' }
    method a($x) { "a$x" }
    method s() { self.m }
    method t($x) { self.a($x) }
    method who() { self.^name }
    method def() { self.defined ?? 'object' !! 'type' }
    method d() { self.def }
    method !p() { 'private' }
    method q() { self!p }
    method n(:$k = 'none') { "k=$k" }
    method nn($v) { self.n(k => $v) }
    method slurp-count(*@x) { @x.elems }
    method nxt() { 'P' }
}
class D is P { method m() { 'Dm' }; method nxt() { 'D' ~ callsame } }

is each-of({ P.m }), 'm', 'P.m';
is each-of({ P.a(1) }), 'a1', 'P.a(1)';
is each-of({ P.a($_ % 3) }), 'a0 a1 a2', 'P.a with changing values';
is each-of({ P.a($_ %% 2 ?? 'x' !! 1.5) }), 'ax a1.5', 'P.a with changing types';
is each-of({ P.s }), 'm', 'self.m on a type object';
is each-of({ P.t($_ % 2) }), 'a0 a1', 'self.a($x) on a type object';
is each-of({ D.s }), 'Dm', 'self.m finds the subclass method';
is each-of({ ($_ %% 2 ?? P !! D).s }), 'm Dm', 'two classes at one site';
is each-of({ ($_ %% 2 ?? P !! D).who }), 'P D', 'self is the class called on';
is each-of({ P.q }), 'private', 'a private method of a type object';
is each-of({ P.nn($_ % 2) }), 'k=0 k=1', 'a named argument';
is each-of({ P.slurp-count(|(1 xx $_ % 3)) }), '0 1 2', 'a slip of changing length';
is each-of({ D.nxt }), 'DP', 'callsame from a type object method';

# One site, both an object and the type object.
is each-of({ ($_ %% 2 ?? P !! P.new).def }), 'type object', 'type object and instance at one site';
is each-of({ ($_ %% 2 ?? P !! P.new).d }), 'type object', 'the same through self';

class M {
    multi method k(M:U:) { 'U' }
    multi method k(M:D:) { 'D' }
    multi method k(M:U: Int $x) { "UI" }
    multi method k(M:U: Str $x) { "US" }
    method kk() { self.k }
    method kx($x) { self.k($x) }
}
is each-of({ ($_ %% 2 ?? M !! M.new).k }), 'U D', 'a multi on the definedness of the invocant';
is each-of({ ($_ %% 2 ?? M !! M.new).kk }), 'U D', 'the same through self';
is each-of({ M.kx($_ %% 2 ?? 1 !! 'a') }), 'UI US', 'a multi on the argument type';

class Pr {
    proto method z(|) { 'proto-' ~ {*} }
    multi method z() { 'z' }
    method y() { self.z }
}
is each-of({ Pr.y }), 'proto-z', 'a proto body runs on every call';

# Roles: the call runs on the role's pun.
role R0 { method m() { 'r0' }; method s() { self.m }; method who() { self.^name }; method def() { self.defined } }
role RT[::T = Any] { method m() { 'rt' }; method s() { self.m }; method t() { T.^name }; method a(T $x) { "a$x" } }
is each-of({ R0.m }), 'r0', 'a role type object';
is each-of({ R0.s }), 'r0', 'self.m on it';
is each-of({ R0.who }), 'R0', 'the name of its pun';
is each-of({ R0.def }), 'False', 'its pun is a type object';
is each-of({ RT.m }), 'rt', 'a parametric role with defaults';
is each-of({ RT.t }), 'Any', 'its default type parameter';
is each-of({ RT[Int].t }), 'Int', 'a given type parameter';
is each-of({ ($_ %% 2 ?? RT[Int] !! RT[Str]).t }), 'Int Str', 'two parameterizations at one site';
is each-of({ ($_ %% 3 ?? RT !! $_ %% 2 ?? RT[Int] !! R0).m }), 'rt r0', 'roles of different kinds at one site';
is each-of({ try { RT[Int].a($_ %% 2 ?? 1 !! 'x') } // 'refused' }), 'a1 refused', 'a parameter typed by the type parameter';
ok RT.HOW.WHAT !=== P.HOW.WHAT, 'a called role is still a role';
class DoesR does RT[Str] { }
is each-of({ DoesR.t }), 'Str', 'the type object of a class that does the role';

# What changes the answer after the site recorded one. Rakudo keeps the old
# answer at a site that already ran, for the two marked cases.
sub rakudo-keeps-old() { todo 'the site keeps its old answer' if $*RAKU.compiler.name eq 'rakudo' }
class W { method m() { 'old' }; method s() { self.m } }
sub call-w() { W.s }
is each-of({ call-w }), 'old', 'before a wrap';
my $h = W.^find_method('m').wrap({ 'wrapped-' ~ callsame });
rakudo-keeps-old;
is each-of({ call-w }), 'wrapped-old', 'after a wrap';
W.^find_method('m').unwrap($h);
is each-of({ call-w }), 'old', 'after the unwrap';

class E { method m() { 'E' } }
class F is E { }
sub call-f() { F.m }
is each-of({ call-f }), 'E', 'an inherited method';
F.^add_method('m', method () { 'F' });
rakudo-keeps-old;
is each-of({ call-f }), 'F', 'a method added later';

sub opt($c) { $c.?m // 'none' }
is each-of({ opt($_ %% 2 ?? P !! Int) }), 'm none', '.?m on a class with and without it';

dies-ok { for ^40 { my $c = $_ == 39 ?? Int !! P; $c.s } }, 'a class without the method still dies';
