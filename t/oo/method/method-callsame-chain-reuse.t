use Test;

plan 46;

# Every case runs several times: the first call of a method builds what later
# calls of the class reuse.
sub thrice(&b) { (b() for ^3).List }

class P {
    has $.log = '';
    has @.seen;
    method m($x) { "P$x" }
    method none() { 'P' }
    method add($s) { $!log ~= "p$s"; self }
    method named(:$k = 'd', *%rest) { "P$k" ~ %rest.keys.sort.join }
    method many(*@a) { @a.elems ~ @a.join }
    method deflt($x, $y = $x + 1) { "$x,$y" }
    method typed(Int $n) { $n * 2 }
    method me() { self.^name }
}
class Q is P {
    method m($x) { nextsame; 'not reached' }
    method none() { callsame() ~ 'Q' }
    method add($s) { self.seen.push: "q$s"; callsame }
    method named(:$k = 'e', *%rest) { callsame() ~ 'Q' }
    method many(*@a) { nextwith(|@a, 'z') }
    method deflt($x, $y = 10) { callwith($x) ~ '|' ~ (callsame() // 'none') }
    method typed($n) { callwith($n.Int) + 1 }
    method me() { 'Q:' ~ callsame }
}
class R is Q {
    method m($x) { 'R' ~ callsame() }
    method none() { callsame() ~ 'R' }
    method me() { 'R:' ~ callsame }
}

is-deeply thrice({ Q.new.m(1) }), ('P1' xx 3).List, 'nextsame';
is-deeply thrice({ R.new.m(1) }), ('RP1' xx 3).List, '... through two levels';
is-deeply thrice({ Q.new.none }), ('PQ' xx 3).List, 'callsame, no arguments';
is-deeply thrice({ R.new.none }), ('PQR' xx 3).List, '... through two levels';
is-deeply thrice({ Q.new.add('a').add('b').log }), ('papb' xx 3).List, 'an attribute written by the parent';
is-deeply thrice({ Q.new.add('a').seen.List }), (('qa',) xx 3).List, 'and one by the child';
is-deeply thrice({ Q.new.named(:k<v>, :z, :y) }), ('PvyzQ' xx 3).List, 'named arguments pass on';
is-deeply thrice({ Q.new.named }), ('PdQ' xx 3).List, '... and an omitted one takes the parent default';
is-deeply thrice({ Q.new.many(1, 2) }), ('312z' xx 3).List, 'nextwith, slurpy';
is-deeply thrice({ Q.new.typed('4') }), (9 xx 3).List, 'callwith, another type';
is-deeply thrice({ R.new.me }), ('R:Q:R' xx 3).List, 'the invocant stays the receiver';
is-deeply thrice({ Q.new.deflt(3) }), ('3,4|none' xx 3).List, 'callwith uses the candidate up';

# One chain per class of the receiver.
my @objects = Q.new, R.new, Q.new, R.new;
is-deeply @objects.map(*.none).List, <PQ PQR PQ PQR>, 'one call site, two classes';

# The arguments choose the candidate of a multi, the class does not.
class M1 { multi method v(Int $x) { "int$x" }; multi method v(Str $x) { "str$x" }; multi method v($x) { 'any' } }
class M2 is M1 { multi method v(Int $x) { 'M2' ~ callsame() }; multi method v(Str $x) { 'M2' ~ callsame() } }
is-deeply (1, 'a', 2, 'b').map({ M2.new.v($_) }).List, <M2int1 M2stra M2int2 M2strb>, 'multi methods';
class M3 is M1 { method v($x) { 'M3' ~ callsame() } }
is-deeply (1, 'a', 2.5, 2).map({ M3.new.v($_) }).List, <M3int1 M3stra M3any M3int2>, 'an only method over multis';

# Nothing behind the method, and a built-in behind it.
class Lone { method x { callsame } ; method gist { 'G' ~ (callsame() ~~ /Lone/ ?? 'ok' !! 'no') } }
is-deeply thrice({ Lone.new.x }), (Nil, Nil, Nil).List, 'nothing behind the method';
is-deeply thrice({ Lone.new.gist }), ('Gok' xx 3).List, 'the built-in gist';
class Acc is P { method log { 'A' ~ callsame } }
is-deeply thrice({ Acc.new(log => 'l').log }), ('Al' xx 3).List, 'an accessor of the parent';
class L is Array { method elems { 100 + callsame } }
is-deeply thrice({ my $l = L.new; $l.push(1); $l.elems }), (101, 101, 101).List, 'the storage of an Array subclass';
class Own { method new(*%h) { callwith(|%h) }; has $.a }
is-deeply thrice({ Own.new(:a(5)).a }), (5, 5, 5).List, 'Mu.new';

# The redispatch from other places than the method's own body.
sub helper { callsame }
class H is P { method m($x) { 'H' ~ helper() } }
is-deeply thrice({ H.new.m(2) }), ('HP2' xx 3).List, 'from a sub the method calls';
class B is P { method m($x) { my $r; for $x + 1 { $r = callwith($_) }; $r } }
is-deeply thrice({ B.new.m(2) }), ('P3' xx 3).List, 'from a loop';
class I is P { method m($x) { if $x > 1 { nextsame } else { 'small' } } }
is-deeply (1, 2, 1, 3).map({ I.new.m($_) }).List, <small P2 small P3>, 'from a branch';
class T is P { method m($x) { try { callsame() ~ 'T' } // 'died' } }
is-deeply thrice({ T.new.m(2) }), ('P2T' xx 3).List, 'from a try';
class N is P { method m($x) { nextcallee()(self, $x + 1) } }
is-deeply thrice({ N.new.m(2) }), ('P3' xx 3).List, 'nextcallee';
class LC is P { method m($x) { lastcall; callsame() // 'none' } }
is-deeply thrice({ LC.new.m(2) }), ('none' xx 3).List, 'lastcall';

# A method the redispatch reaches redispatches elsewhere.
class In is P { method m($x) { 'I' ~ Q.new.m(7) ~ callsame() } }
is-deeply thrice({ In.new.m(2) }), ('IP7P2' xx 3).List, 'another redispatch before one\'s own';

# Containers.
class W1 { method w($x is rw) { $x ~= '1' } }
class W2 is W1 { method w($x is rw) { $x ~= '2'; callsame; $x ~= '3' } }
sub written { my $v = 'v'; W2.new.w($v); $v }
is-deeply thrice(&written), ('v213' xx 3).List, 'an is rw parameter';
class C1 { method c($x) { $x.^name } }
class C2 is C1 { method c(\x) { nextsame } }
is-deeply thrice({ C2.new.c(3) }), ('Int' xx 3).List, 'a sigilless parameter';

# Errors.
class D1 { method d(Int $x) { $x } }
class D2 is D1 { method d($x) { callsame } }
for ^2 { throws-like { D2.new.d('s') }, X::TypeCheck::Binding::Parameter, 'the parent refuses the argument' }
class E1 { method e { die 'E1' } }
class E2 is E1 { method e { callsame; CATCH { default { return 'caught ' ~ .message } } } }
is-deeply thrice({ E2.new.e }), ('caught E1' xx 3).List, 'an exception of the parent';

# The program changes under the chain.
class Z1 { method z { 'Z1' } }
class Z2 is Z1 { method z { 'Z2' ~ callsame } }
sub ask { Z2.new.z }
Z1.^find_method('z').wrap(method () { '<' ~ callsame() ~ '>' });
is-deeply thrice(&ask), ('Z2<Z1>' xx 3).List, 'the parent is wrapped';
class Y1 { }
class Y2 is Y1 { method y { 'Y2' ~ (callsame() // '-') } }
sub ask-y { Y2.new.y }
is-deeply thrice(&ask-y), ('Y2-' xx 3).List, 'nothing in the parent';
Y1.^add_method('y', method () { 'Y1' });
is-deeply thrice(&ask-y), ('Y2Y1' xx 3).List, 'a method added to the parent';
role Mix { method m($x) { 'mix' ~ callsame } }
my $mixed = Q.new but Mix;
is-deeply thrice({ $mixed.m(4) }), ('mixP4' xx 3).List, 'a mixin over the chain';

# What `callwith` / `nextwith` hand on.
class A1 { method a($x, |c) { $x.raku ~ c.list.elems ~ c.hash.keys.sort.join } }
class A2 is A1 {
    has $.how;
    method a($x) {
        my @l = 1, 2;
        my %h = :a(1);
        my $s = 's';
        given $!how {
            when 'array' { nextwith(@l) }
            when 'hash' { nextwith(%h, 1) }
            when 'slip' { nextwith(|@l, |%h) }
            when 'named' { nextwith($s, :b, 3) }
            when 'junction' { callwith(any(1, 2)).^name }
            when 'none' { nextwith(Int) }
        }
    }
}
is-deeply thrice({ A2.new(how => 'array').a(0) }), ('$[1, 2]0' xx 3).List, 'an array';
is-deeply thrice({ A2.new(how => 'hash').a(0) }), ('${:a(1)}1' xx 3).List, 'a hash and a number';
is-deeply thrice({ A2.new(how => 'slip').a(0) }), ('11a' xx 3).List, 'slips';
is-deeply thrice({ A2.new(how => 'named').a(0) }), ('"s"1b' xx 3).List, 'a named argument';
is-deeply thrice({ A2.new(how => 'junction').a(0) }), ('Junction' xx 3).List, 'a junction';
is-deeply thrice({ A2.new(how => 'none').a(0) }), ('Int0' xx 3).List, 'a type object';
class A3 is A1 { method a($x) { my sub callwith($v) { "own $v" }; callwith($x) } }
is-deeply thrice({ A3.new.a(4) }), ('own 4' xx 3).List, 'a sub of that name';

# A junction handed on threads over the parent's parameter.
class J1 { method j($x, :$n) { '<' ~ $x ~ ($n // '') ~ '>' } }
class J2 is J1 { method j($x) { callwith(any(1, 2)) } }
class J3 is J1 { method j(Mu $x) { callsame } }
class J4 is J1 { method j($x) { callwith($x, :n(all(1, 2))) } }
is-deeply thrice({ J2.new.j(0).raku }), ('any("<1>", "<2>")' xx 3).List, 'callwith a junction';
is-deeply thrice({ J3.new.j(1 | 2).raku }), ('any("<1>", "<2>")' xx 3).List, 'callsame, the own parameter takes it whole';
is-deeply thrice({ J4.new.j(0).raku }), ('all("<01>", "<02>")' xx 3).List, 'a named junction';
