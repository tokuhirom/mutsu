use Test;

# The deferral frame holds each candidate as a shared method declaration
# (ADR-12875 D2): repeated callsame / nextwith / nextcallee calls and a
# wrapped method's chain keep giving rakudo's answers call after call.

plan 5;

class A { method m($x) { "A$x" } }
class B is A { method m($x) { "B" ~ callsame } }
class C is B { method m($x) { "C" ~ nextwith($x + 1) } }
my $o = C.new;
is (^3).map({ $o.m(1) }).join(","), "BA2,BA2,BA2",
    'nextwith then callsame through two inherited candidates, repeatedly';

class W { method w { "w" } }
W.^find_method('w').wrap(my method (|c) { "<" ~ callsame() ~ ">" });
is (^3).map({ W.new.w }).join(","), "<w>,<w>,<w>",
    'a wrapped method reaches its candidate on every call';

class P { method n { "P" } }
class Q is P { method n { my &next = nextcallee; "Q" ~ next(self) } }
is Q.new.n ~ Q.new.n, "QPQP", 'nextcallee hands on the next candidate each call';

class R is A { method m($x) { "R" ~ callsame } }
is R.new.m("x"), "RAx", 'callsame forwards the original arguments';

class D is A { method m($x) { "D" ~ callwith($x ~ "!") } }
is (^2).map({ D.new.m("q") }).join(","), "DAq!,DAq!", 'callwith with new arguments, repeatedly';
