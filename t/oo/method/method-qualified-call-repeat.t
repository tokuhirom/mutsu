use Test;

# A qualified method call repeated in a loop keeps answering what the full
# dispatch answers: the qualifier's method, its attribute writes, deferral
# along the qualifier's chain, a lexical class of the same name in another
# scope, and a role mixed into the receiver later.

plan 9;

class A {
    has $.count is rw = 0;
    method m($x) { $!count++; "A::m($x)" }
    method chain() { "A" }
}
class B is A {
    method m($x) { "B::m($x)" }
    method viaA($x) { self.A::m($x) }
    method chain() { "B>" ~ callsame }
}
class C is B {
    method chain() { "C>" ~ callsame }
    method viaB() { self.B::chain }
}

my $b = B.new;
my @r = (^3).map({ $b.viaA($_) });
is-deeply @r, ['A::m(0)', 'A::m(1)', 'A::m(2)'], 'qualified call reaches A::m every time';
is $b.count, 3, 'attribute writes of the qualified method stick';
is $b.m(9), 'B::m(9)', 'the unqualified call still reaches B::m';

my $c = C.new;
is-deeply (^3).map({ $c.viaB }).List, ('B>A', 'B>A', 'B>A'),
    'callsame in a qualified call follows the qualifier chain';

# Two scopes, each with a lexical class P: the qualifier names the one in scope.
{
    my class P { method who() { 'P1' } }
    my class Q is P { method ask() { self.P::who } }
    is-deeply (^3).map({ Q.new.ask }).List, <P1 P1 P1>, 'first lexical P';
}
{
    my class P { method who() { 'P2' } }
    my class Q is P { method ask() { self.P::who } }
    is-deeply (^3).map({ Q.new.ask }).List, <P2 P2 P2>, 'second lexical P';
}

# A method mixed in at run time on the receiver is not the qualified one.
class M { method m() { 'M' } }
class M2 is M { method go() { self.M::m } }
my $m = M2.new;
is $m.go, 'M', 'warm';
$m does role { method m() { 'role' } };
is $m.go, 'M', 'qualified call ignores the mixed-in method';

# Not inherited is still an error after the site is warm.
class X1 { method m() { 1 } }
class X2 { method go($o) { $o.X1::m } }
X2.new.go(X1.new) for ^3;
dies-ok { X2.new.go(X2.new) }, 'qualifier not in the receiver MRO dies';
