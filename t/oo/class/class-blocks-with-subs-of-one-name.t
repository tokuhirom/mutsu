use Test;

# The variable of a block in a class body belongs to the `our sub` declared
# there, whatever another class of the file calls its own sub, method or
# package variable.

plan 17;

class AOne { my $z = 4; if 1 { my $z = 24; our sub f { $z } } }
class ATwo { my $z = 4; if 1 { my $z = 14; our sub f { $z } } }
is (AOne::f(), ATwo::f()), (24, 14), 'an `our sub` of one name in two classes';

class BOne { my $z = 4; if 1 { my $z = 24; our sub f { { $z }() } } }
class BTwo { my $z = 4; for 1..2 { my $z = 14; our sub f { { $z }() } } }
is (BOne::f(), BTwo::f()), (24, 14), '... read from closures';

class COne { my $z = 4; if 1 { my $z = 24; our sub f { $z++; $z } } }
class CTwo { my $z = 4; if 1 { my $z = 14; our sub f { $z++; $z } } }
is (COne::f(), CTwo::f(), COne::f(), CTwo::f()), (25, 15, 26, 16), '... and stepped';

class DOne { my $z = 4; if 1 { my $z = 24; our sub f { $z } } }
class DTwo { our sub f { 3 } }
is (DOne::f(), DTwo::f(), DOne::f()), (24, 3, 24), '... where the other reads no variable';

class EOur { our $z = 4 }
class EStep {
    my $z = 4;
    if 1 { my $z = 14; our sub f { $z++; $z }; method m { $z += 10; $z } }
    our sub g { $z }
}
is EStep::f(), 15, 'a step, beside a class with a package variable of the name';
is EStep.m, 25, '... in a method';
is EStep::g(), 4, '... leaves the variable of the class alone';

class EBare { my $z = 4; { my $z = 14; our sub h { $z++; $z } }; our sub i { $z } }
is (EBare::h(), EBare::i()), (15, 4), '... in a bare block';

class EArray { my @z = 4; if 1 { my @z = 14; our sub f { @z.push: 1; @z } }; our sub g { @z } }
is-deeply (EArray::f().List, EArray::g().List), ((14, 1), (4,)), '... an array';

class FSub { my $z = 4; if 1 { my $z = 14; our sub f { $z++; $z } } }
FSub::f();
class FMethod { our $z = 4; if 1 { { my $z = 14 }; method f { $z } } }
is FMethod.f, 4, 'a method that shares only its name with the sub';
class FFor { our $z = 4; for 1..2 { my $z = 24; method f { (1, 2).map({ $z }).join(' ') } } }
is FFor.f, '24 24', '... in a block of its own';

sub around { my $k = 1; my sub f { $k }; class G { method f { my $k = 3; f() ~ $k } }; G.f }
is around(), '13', 'a method that calls a sub of its own name';

sub added { my $k = 5; my sub foo($) { $k++ }; my $c = class { }; $c.^add_method('foo', &foo); $c.foo; $c.foo; $k }
is added(), 7, 'a sub added as a method keeps its variable';

# A block that holds a class makes the program compile in another order.
class HOur { our $z = 4 }
class HSplit {
    my $z = 4; my @a = 4; my $b = 4;
    if 1 {
        my $z = 14; my @a = 14; my $b = 14;
        our sub f { $z++; $z }
        method m { $z += 10; $z }
        method n { $z }
        method a { @a.push: 1; @a }
        method b { $b := 3; $b }
        my &c = { $z += 1 };
        c();
    }
    our sub g { $z }
    our sub h { @a }
    our sub i { $b }
}
is (HSplit::f(), HSplit.m, HSplit.n, HSplit::g()), (16, 26, 26, 4), 'a block of a class, beside a class in a block';
is-deeply (HSplit.a.List, HSplit::h().List), ((14, 1), (4,)), '... an array';
is (HSplit.b, HSplit::i()), (3, 4), '... a bound variable';
class HInner { our $z = 4; if 1 { { my $z = 14; our sub e { $z } }; our sub f { $z } } }
is (HInner::f(), HInner::e()), (4, 14), '... after a block inside that declares the variable';
{ class HNested { } }
