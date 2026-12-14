use Test;

# A Method-object call replays the receiver's method-call plan when the
# receiver resolves the name to the object's own declaration (ADR-12875 D5),
# and keeps the owner-bound call otherwise. Every answer matches rakudo.

plan 13;

class A { has $.v = 1; method m($x) { "A{$x}{$!v}" }; method n { "An" } }
class B is A { method n { "Bn" } }

my $o = A.new;
my $m = A.^find_method('m');
is (^3).map({ $o.$m($_) }).join(","), "A01,A11,A21", '$obj.$meth(...) repeatedly';
is (^3).map({ $m($o, $_) }).join(","), "A01,A11,A21", '$meth($obj, ...) repeatedly';
is $o.m(5), "A51", 'the plain call agrees';

my $an = A.^find_method('n');
is (^2).map({ B.new.$an() }).join(","), "An,An",
    "an ancestor's Method object on a subclass that overrides it runs the ancestor's body";
is B.new.n, "Bn", 'the plain call on the subclass runs its override';

my $bm = B.^find_method('m');
is B.new(v => 7).$bm(2), "A27", 'an inherited method found through the subclass';

class C { has $.c = 0; method bump { $!c++; $!c } }
my $c = C.new;
my $bump = C.^find_method('bump');
is (^3).map({ $c.$bump() }).join(","), "1,2,3", 'attribute writes persist across calls';
is $c.c, 3, 'the instance sees every write';

class D { method d(Int $i) { "int$i" } }
my $dm = D.^find_method('d');
is D.new.$dm(3), "int3", 'a typed parameter binds';
throws-like { D.new.$dm("x") }, X::TypeCheck::Binding, 'a typed parameter still checks';

class E { has $.e is rw = 1; method e2 { $.e * 2 } }
my $e2 = E.^find_method('e2');
my $eo = E.new;
my $first = $eo.$e2();
$eo.e = 5;
is "$first {$eo.$e2()}", "2 10", 'the method reads the current attribute value';

my $cl = A.^find_method('n').clone;
$cl.wrap(-> |c { "W" ~ callsame });
is $o.$cl(), "WAn", 'a wrapped clone runs its own chain';
is $o.n, "An", 'the original method stays unwrapped';
