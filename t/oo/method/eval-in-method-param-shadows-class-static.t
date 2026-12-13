use Test;
use MONKEY-SEE-NO-EVAL;

# An `EVAL` inside a method reads the method's own binding of a name before
# a same-named class-body `my` (#21673).

plan 9;

class A { method m($pos) { EVAL '$pos' } }
is A.new.m(1), 1, 'parameter with no class-body static of the same name';

class B { my $pos = 'static'; method m($pos) { EVAL '$pos' } }
is B.new.m(2), 2, 'parameter shadows a same-named class-body my';

class D { my $pos = 'static'; method m() { my $pos = 4; EVAL '$pos' } }
is D.new.m, 4, 'method my shadows a same-named class-body my';

class E { my $pos = 'static'; method m($pos) { for 1 { return EVAL '$pos' } } }
is E.new.m(6), 6, 'EVAL in a block inside the method';

class F { my $pos = 'static'; method m($pos) { EVAL 'my $c = { $pos }; $c()' } }
is F.new.m(7), 7, 'closure made inside the EVAL';

class G { my $pos = 'static'; method m() { EVAL '$pos' } }
is G.new.m, 'static', 'without a shadowing binding the class-body my is read';

class H { my $pos = 'static'; method m($pos is copy) { EVAL q[$pos = 9]; $pos } }
is H.new.m(8), 9, 'assignment in the EVAL writes the parameter';

class J { my $n = 0; method inc { EVAL '$n++' }; method n { $n } }
J.new.inc for ^3;
is J.new.n, 3, 'EVAL still writes an unshadowed class-body my';

package P { my $v = 'pkg'; our sub f($v) { EVAL '$v' } }
is P::f('arg'), 'arg', 'sub parameter shadows a same-named package my';
