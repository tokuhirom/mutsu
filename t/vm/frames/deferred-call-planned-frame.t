use Test;

# A deferred call into a candidate (callsame, nextsame, callwith, nextwith)
# enters the frame its plan decided (ADR-12875 D4). The plan is keyed on the
# receiver class, the candidate and the argument types, so each of these
# keeps giving rakudo's answer call after call.

plan 10;

class A { has $.n = 1; method m($x) { "A" ~ $x * $!n } }
class B is A { method m($x) { "B" ~ callsame } }
is (^3).map({ B.new(:n($_ + 1)).m(2) }).join(","), "BA2,BA4,BA6",
    'callsame into the parent reads each instance\'s own attribute';

class C is A { method m($x) { "C" ~ callwith($x ~ "") } }
is (^2).map({ C.new.m(2) }).join(","), "CA2,CA2", 'callwith with a Str argument';
class C2 is A { method m($x) { "C" ~ callwith(+$x + 1) } }
is (^2).map({ C2.new.m(2) ~ C2.new.m(2.5) }).join(","), "CA3CA3.5,CA3CA3.5",
    'callwith with arguments of other types keys another plan';

class T { method t(Int $x) { "T$x" } }
class U is T { method t($x) { "U" ~ callwith($x) } }
is U.new.t(4), "UT4", 'a typed parameter binds through the deferral';
throws-like { U.new.t("s") }, X::TypeCheck::Binding::Parameter,
    'the typed parameter still checks after the plan exists';

class R { method r($x is rw) { $x ~= "R" } }
class S is R { method r($x is rw) { $x ~= "S"; callsame } }
my $v = "";
S.new.r($v) for ^2;
is $v, "SRSR", 'an is rw parameter is written through callsame';

class K { method k($x) { $x + 1 } }
class L is K { method k($x) { callsame() * 2 } }
is (^3).map({ L.new.k($_) }).join(","), "2,4,6", 'an arithmetic parent body, repeatedly';

class N { method n(*%h) { %h.keys.sort.join } }
class O is N { method n(*%h) { "O" ~ callsame } }
is O.new.n(:a, :b), "Oab", 'named arguments into a slurpy hash';

class D { has $.d = 5; method d2 { $!d * 2 } }
class E is D { has $.e = 7; method d2 { callsame() + $!e } }
is E.new.d2 ~ "," ~ E.new(:d(1)).d2, "17,9", 'attribute defaults of both classes';

class W is A { method m($x) { "W" ~ nextsame } }
is (^2).map({ W.new.m(3) }).join(","), "A3,A3", 'nextsame hands on and does not return';
