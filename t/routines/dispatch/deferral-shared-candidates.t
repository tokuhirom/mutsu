use Test;

# The deferral candidates of a (class, method) pair are shared declarations,
# built once per type change and handed to every callsame/nextsame frame
# (ADR-12875 D2). Repeated deferrals keep rakudo's answers, and a class
# declared between calls gets its own candidate list.

plan 6;

class A { has $.n = 0; method m($x) { "A$x" ~ $!n } }
class B is A { method m($x) { "B" ~ callsame } }
class C is B { method m($x) { "C" ~ callsame } }
is (^3).map({ C.new(:n($_)).m(1) }).join(","), "CBA10,CBA11,CBA12",
    'callsame through two parents, with each instance\'s own attribute';

class M { multi method k(Int $x) { "I" ~ callsame }; multi method k(Any $x) { "A" } }
is (^2).map({ M.new.k(1) }).join(","), "IA,IA", 'callsame between multi candidates, repeatedly';
is M.new.k("s"), "A", 'a non-matching multi candidate is still left out';

class P { method v { "P" } }
class Q is P { method v { "Q" ~ callsame } }
my $q = Q.new;
is $q.v, "QP", 'callsame into the parent';

class R is Q { method v { "R" ~ callsame } }
is R.new.v ~ "," ~ $q.v, "RQP,QP", 'a new subclass between calls gets its own candidate list';

class S is A { method m($x) is rw { my $r = callsame; "S$r" } }
is S.new.m(5), "SA50", 'a trait on the deferring method does not change the candidates';
