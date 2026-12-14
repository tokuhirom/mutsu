use Test;

# Calling the callable `nextcallee` hands out runs its method candidate in
# the candidate's planned frame (ADR-12875 D4), as a deferred call does.
# Each of these keeps rakudo's answer call after call.

plan 8;

# The Method::Protected shape: a wrapper that takes the next candidate and
# calls it inside a block.
my &guarded = my method (|c) {
    my &original = nextcallee;
    self.LOCK.protect: { original(self, |c) }
};
class F {
    has %!h;
    has $!lock = Lock.new;
    method LOCK { $!lock }
    method pick($k) { %!h{$k}++; %!h{$k} }
}
F.^find_method('pick').wrap(&guarded.clone);
my $f = F.new;
is (^3).map({ $f.pick('x') }).join(","), "1,2,3", 'a wrapped method reached through nextcallee keeps its attribute';

my &raw-guarded = my method (|c) is raw {
    my &original = nextcallee;
    self.LOCK.protect: { original(self, |c) }
};
class G {
    has %!h;
    has $!lock = Lock.new;
    method LOCK { $!lock }
    method it($k) is raw { %!h{$k} }
}
G.^find_method('it').wrap(&raw-guarded.clone);
my $g = G.new;
$g.it("z") = 5;
$g.it("z")++ for ^2;
is $g.it("z"), 7, 'an is raw candidate hands its container back through nextcallee';

class A { method m($x) { "A$x" } }
class B is A { method m($x) { "B" ~ callsame } }
class C is B { method m($x) { my &n = nextcallee; "C" ~ n(self, $x) } }
is (^2).map({ C.new.m(1) }).join(","), "CBA1,CBA1", 'callsame inside a nextcallee candidate continues the chain';

class D is A { method m($x) { my &n = nextcallee; "D" ~ n(self, $x + 1) ~ n(self, "s") } }
is D.new.m(1), "DA2As", 'one callee called twice with arguments of other types';

role R { method r($x) { "R$x" ~ self.WHAT.^name } }
class P1 does R { }
class P2 does R { }
class Q1 is P1 { method r($x) { my &n = nextcallee; "Q" ~ n(self, $x) } }
class Q2 is P2 { method r($x) { my &n = nextcallee; "Q" ~ n(self, $x) } }
is Q1.new.r(1) ~ "," ~ Q2.new.r(2) ~ "," ~ Q1.new.r(3), "QR1Q1,QR2Q2,QR3Q1",
    'a role method composed into two classes runs as each one\'s candidate';

class T { method t(Int $x) { "T$x" } }
class U is T { method t($x) { my &n = nextcallee; "U" ~ n(self, $x) } }
is U.new.t(3), "UT3", 'a typed candidate parameter binds';
throws-like { U.new.t("no") }, X::TypeCheck::Binding::Parameter,
    'and still checks after the plan exists';

class V { has $.v = 2; method v2 { $!v * 10 } }
class W is V { method v2 { my &n = nextcallee; n(self) + 1 } }
is W.new.v2 ~ "," ~ W.new(:v(5)).v2, "21,51", 'each invocant\'s own attributes';
